(function (root, factory) {
  if (typeof module === "object" && module.exports) {
    module.exports = factory();
    return;
  }

  root.AbapParser = factory();
})(typeof globalThis !== "undefined" ? globalThis : (typeof self !== "undefined" ? self : this), function () {
  "use strict";

  class AbapObject {
    constructor({
      id = null,
      parent = null,
      objectType,
      file,
      lineStart,
      raw,
      block = null,
      extras = null,
      comment,
      keywords,
      values,
      children = []
    }) {
      this.id = id;
      this.parent = parent;
      this.objectType = objectType;
      this.file = file;
      this.lineStart = lineStart;
      this.raw = raw;
      this.block = block;
      this.extras = extras;
      this.comment = comment;
      if (keywords && Object.keys(keywords).length) {
        this.keywords = keywords;
      }
      if (values && Object.keys(values).length) {
        this.values = values;
      }
      this.children = children;
    }
  }

  const registeredConfigs = [];
  const genericGrammarConfigs = new Map();
  const ABAP_IDENTIFIER_PATTERN = "(?:[A-Za-z_][A-Za-z0-9_]*|\\/[A-Za-z0-9_]+\\/[A-Za-z_][A-Za-z0-9_]*)";
  const ABAP_STATIC_METHOD_CALL_PATTERN = new RegExp(
    `^(${ABAP_IDENTIFIER_PATTERN}=>${ABAP_IDENTIFIER_PATTERN}(?:~${ABAP_IDENTIFIER_PATTERN})?)\\s*\\(([\\s\\S]*)\\)$`,
    "i"
  );
  const ABAP_METHOD_CALL_TARGET_PATTERN = new RegExp(
    `^((?:<[^>]+>|${ABAP_IDENTIFIER_PATTERN})(?:->|=>)(?:${ABAP_IDENTIFIER_PATTERN}~)?${ABAP_IDENTIFIER_PATTERN})\\s*\\(`,
    "i"
  );
  const ABAP_CONSTRUCTOR_METHOD_CALL_PATTERN = new RegExp(
    `^(NEW\\s+${ABAP_IDENTIFIER_PATTERN}\\s*\\([\\s\\S]*\\)\\s*->\\s*${ABAP_IDENTIFIER_PATTERN})\\s*\\(([\\s\\S]*)\\)$`,
    "i"
  );
  const ABAP_BARE_METHOD_CALL_PATTERN = new RegExp(
    `^(${ABAP_IDENTIFIER_PATTERN})\\s*\\(([\\s\\S]*)\\)$`,
    "i"
  );
  const declarationCommentObjects = new Set([
    "CLASS-DATA",
    "CLASS-METHODS",
    "CLASS",
    "CONSTANTS",
    "DATA",
    "FIELD-SYMBOLS",
    "FORM",
    "METHOD",
    "METHODS",
    "PARAMETERS",
    "RANGES",
    "SELECT-OPTIONS",
    "STATICS",
    "TABLES",
    "TYPES"
  ]);
  const whileStatementConfig = normalizeConfig({
    object: "WHILE",
    match: { startKeyword: "WHILE" },
    extras: { type: "ifCondition" },
    block: { endKeyword: "ENDWHILE" },
    keywordLabels: { WHILE: "stmt", AND: "and", OR: "or", NOT: "not", IS: "is", INITIAL: "initial" },
    captureRules: [{ after: "WHILE", name: "condition", label: "condition", capture: "rest" }]
  });
  // These constructs have delimiters whose contents are not ABAP statements.
  // Keep them in the canonical parser so the Viewer does not need a generated
  // config refresh merely to avoid splitting foreign SQL or macro bodies.
  const nativeSqlStatementConfig = normalizeConfig({
    object: "EXEC_SQL",
    match: { startPhrase: "EXEC SQL" },
    keywordLabels: { "EXEC SQL": "stmt", ENDEXEC: "endexec" },
    keywordPhrases: { "EXEC SQL": "exec-sql" },
    captureRules: [{ after: "EXEC SQL", name: "sql", label: "sql", capture: "rest", stopTokens: ["ENDEXEC"] }]
  });
  const cFunctionCallConfig = normalizeConfig({
    object: "CALL_C_FUNCTION",
    match: { startKeyword: "CALL" },
    keywordLabels: { CALL: "stmt", ID: "id", FIELD: "field" },
    captureRules: [
      { after: "CALL", name: "cfunc", label: "cfunc" },
      { after: "ID", name: "id", label: "id" },
      { after: "FIELD", name: "field", label: "field" }
    ]
  });
  const macroDefinitionConfig = normalizeConfig({
    object: "DEFINE",
    match: { startKeyword: "DEFINE" },
    block: { endKeyword: "END-OF-DEFINITION" },
    keywordLabels: { DEFINE: "stmt" },
    captureRules: [{ after: "DEFINE", name: "name", label: "name" }]
  });

  function buildMacroCallConfig(name) {
    const upperName = String(name || "").trim().toUpperCase();
    return normalizeConfig({
      object: "MACRO_CALL",
      match: { startKeyword: upperName },
      keywordLabels: { [upperName]: "stmt" },
      captureRules: [{ after: upperName, name: "arguments", label: "arguments", capture: "rest" }]
    });
  }

  function registerConfig(config) {
    registeredConfigs.push(normalizeConfig(config));
  }

  function getConfigs() {
    return registeredConfigs.slice();
  }

  function normalizeConfig(config) {
    const normalized = {
      ...config,
      match: config.match || {},
      block: config.block || null,
      keywordLabels: normalizeMapKeys(config.keywordLabels),
      keywordPhrases: normalizeMapKeys(config.keywordPhrases),
      captureRules: normalizeCaptureRules(config.captureRules),
      valueDescriptions: normalizeValueDescriptions(config.valueDescriptions)
    };

    if (normalized.match.startKeyword) {
      normalized.match.startKeyword = String(normalized.match.startKeyword).toUpperCase();
    }

    if (normalized.match.startPhrase) {
      normalized.match.startTokens = String(normalized.match.startPhrase)
        .trim()
        .toUpperCase()
        .split(/\s+/)
        .filter(Boolean);
    } else {
      normalized.match.startTokens = [];
    }

    if (normalized.block && normalized.block.endKeyword) {
      normalized.block = {
        ...normalized.block,
        endKeyword: String(normalized.block.endKeyword).toUpperCase()
      };
    }

    return normalized;
  }

  function normalizeMapKeys(map) {
    if (!map) {
      return {};
    }

    const output = {};
    for (const key of Object.keys(map)) {
      output[String(key).toUpperCase()] = map[key];
    }
    return output;
  }

  function normalizeCaptureRules(rules) {
    if (!Array.isArray(rules)) {
      return [];
    }

    return rules.map((rule) => {
      const after = rule.after || "";
      const afterTokens = String(after)
        .trim()
        .toUpperCase()
        .split(/\s+/)
        .filter(Boolean);

      const stopTokensUpper = Array.isArray(rule.stopTokens)
        ? rule.stopTokens
            .map((token) => String(token).trim().toUpperCase())
            .filter(Boolean)
        : [];

      return {
        ...rule,
        afterTokens,
        capture: rule.capture || "next",
        stopTokensUpper
      };
    });
  }

  function normalizeValueDescriptions(desc) {
    if (!desc) {
      return {};
    }

    const output = {};
    for (const key of Object.keys(desc)) {
      output[key] = normalizeMapKeys(desc[key]);
    }
    return output;
  }

  function parseStatementModel(source, list, fileName) {
    const statements = collectStatements(source.split(/\r?\n/)).flatMap(statement => expandStatementChain(statement, list));
    attachFunctionInterfaceCommentLines(statements, source.split(/\r?\n/));
    const knownInternalTables = collectKnownInternalTables(statements, list, fileName);
    const knownMacros = collectKnownMacros(statements);
    const objects = parseStatements(statements, list, fileName, knownInternalTables, knownMacros);
    const decls = attachDeclarationRefs({ statements, objects, fileName });
    return { statements, objects, decls, knownMacros };
  }

  function collectKnownMacros(statements) {
    const names = new Set();
    for (const statement of statements || []) {
      const match = String(statement && statement.raw || "").trim().match(/^DEFINE\s+([^\s.]+)/i);
      if (match) names.add(String(match[1]).toUpperCase());
    }
    return names;
  }

  // SAP generates the Local Interface as comment lines immediately after the
  // FUNCTION header. It is metadata for that header, not a body statement.
  function attachFunctionInterfaceCommentLines(statements, lines) {
    const sourceLines = Array.isArray(lines) ? lines : [];
    for (const statement of statements || []) {
      if (!/^\s*FUNCTION\b/i.test(String(statement && statement.raw || ""))) {
        continue;
      }

      const start = Number(statement.lineStart || 0);
      if (!start) {
        continue;
      }

      const commentLines = [];
      let index = start;
      while (index < sourceLines.length) {
        const trimmed = String(sourceLines[index] || "").trim();
        if (!trimmed) {
          index += 1;
          continue;
        }
        if (!isCommentLine(trimmed)) {
          break;
        }
        commentLines.push({
          text: normalizeComment(trimmed),
          line: index + 1,
          raw: trimmed
        });
        index += 1;
      }

      const markerIndex = commentLines.findIndex((line) => /LOCAL\s+INTERFACE/i.test(line.text));
      if (markerIndex < 0) {
        continue;
      }
      const interfaceLines = [];
      for (let commentIndex = markerIndex; commentIndex < commentLines.length; commentIndex += 1) {
        const line = commentLines[commentIndex];
        interfaceLines.push(line);
        if (isFunctionInterfaceDivider(line.raw)) {
          break;
        }
      }
      if (interfaceLines.length) {
        statement.functionInterfaceCommentLines = interfaceLines;
      }
    }
  }

  function isFunctionInterfaceDivider(rawLine) {
    return /^[*"]+[*"]?[-_=]{5,}[*"]*\s*$/.test(String(rawLine || "").trim());
  }

  function parseAbapText(content, configs, fileName) {
    const list = Array.isArray(configs) ? configs : registeredConfigs;
    const file = fileName || "";
    const { objects, decls } = parseStatementModel(String(content || ""), list, file);
    return { file, objects, decls };
  }

  function parseAbapTextDetailed(content, configs, fileName) {
    const source = String(content || "");
    const list = Array.isArray(configs) ? configs : registeredConfigs;
    const { statements, objects, decls, knownMacros } = parseStatementModel(source, list, fileName || "");
    const lexed = lexAbapSource(source);
    const tokens = lexed.tokens;
    const spans = splitStatements(tokens, source);
    const lineStarts = buildLineStarts(source);
    const diagnostics = lexed.diagnostics.slice();
    const statementSpanResolver = createAstSpanResolver(spans, tokens, source);
    const syntaxNodes = [];
    const chainItemsBySpan = new Map();
    for (let index = 0; index < statements.length; index += 1) {
      const statement = statements[index];
      const parsed = parseStatement(statement, list, fileName || "", null, () => 0, new Set(), knownMacros) || [];
      const span = statementSpanResolver(statement);
      if (!span) continue;
      if (statement.statementChain) {
        if (!chainItemsBySpan.has(span.spanIndex)) chainItemsBySpan.set(span.spanIndex, []);
        chainItemsBySpan.get(span.spanIndex).push({ ...span, logicalRaw: statement.raw });
      }
      if (parsed.length) {
        const malformedMessage = getSupportedSyntaxError(statement.raw);
        if (malformedMessage) {
          const startLocation = getSourceLocation(source, span.offsetStart, lineStarts);
          const endLocation = getSourceLocation(source, span.offsetEnd, lineStarts);
          diagnostics.push({ code: "SYNTAX_ERROR", severity: "error", message: malformedMessage,
            offsetStart: span.offsetStart, offsetEnd: span.offsetEnd,
            lineStart: startLocation.line, columnStart: startLocation.column,
            lineEnd: endLocation.line, columnEnd: endLocation.column });
        }
        continue;
      }
      const first = getStatementStartKeyword(statement.raw);
      if (blockTerminators.has(first)) continue;
      const startLocation = getSourceLocation(source, span.offsetStart, lineStarts);
      const endLocation = getSourceLocation(source, span.offsetEnd, lineStarts);
      syntaxNodes.push({ kind: "UnsupportedStatement", family: "unsupported", offsetStart: span.offsetStart,
        offsetEnd: span.offsetEnd, lineStart: startLocation.line, columnStart: startLocation.column,
        lineEnd: endLocation.line, columnEnd: endLocation.column, raw: span.raw, children: [] });
      diagnostics.push({ code: "UNSUPPORTED_SYNTAX", severity: "warning",
        message: `Statement is not supported by this parser: ${first || "<empty>"}.`,
        offsetStart: span.offsetStart, offsetEnd: span.offsetEnd,
        lineStart: startLocation.line, columnStart: startLocation.column,
        lineEnd: endLocation.line, columnEnd: endLocation.column });
    }
    const blockAnalysis = collectBlockDiagnostics(tokens, spans, source, lineStarts, chainItemsBySpan);
    diagnostics.push(...blockAnalysis.diagnostics);
    const diagnosticSpanResolver = createAstSpanResolver(spans, tokens, source);
    for (const object of collectAllObjects(objects)) {
      if (!String(object.objectType || "").endsWith("_AMBIGUOUS")) continue;
      const span = diagnosticSpanResolver(object);
      if (!span) continue;
      const location = getSourceLocation(source, span.offsetStart, lineStarts);
      const endLocation = getSourceLocation(source, span.offsetEnd, lineStarts);
      diagnostics.push({ code: "AMBIGUOUS_STATEMENT_KIND", severity: "warning",
        message: `${object.objectType} has syntax shared by multiple ABAP statement families; table symbol information is insufficient to decide.`,
        offsetStart: span.offsetStart, offsetEnd: span.offsetEnd, lineStart: location.line, columnStart: location.column,
        lineEnd: endLocation.line, columnEnd: endLocation.column });
    }
    const ast = {
      kind: "Program",
      children: groupSelectLoopNodes(objectsToAstNodes(objects, spans, tokens, source, lineStarts,
        createAstSpanResolver(spans, tokens, source), blockAnalysis.terminatorsByStartOffset),
        blockAnalysis.terminatorsByStartOffset).concat(syntaxNodes)
        .sort((left, right) => left.offsetStart - right.offsetStart)
    };

    return {
      file: fileName || "",
      ast,
      objects,
      decls,
      diagnostics: diagnostics.sort((left, right) => left.offsetStart - right.offsetStart)
    };
  }

  function getSupportedSyntaxError(raw) {
    const text = String(raw || "").trim();
    const tokens = tokenize(text);
    const first = tokens[0] ? tokens[0].upper : "";
    if (["IF", "ELSEIF", "WHILE"].includes(first)) {
      const condition = text.replace(/^[A-Z]+\b/i, "").replace(/\.\s*$/, "").trim();
      if (!condition) return `${first} requires a condition.`;
      if (/(?:=|<>|<=|>=|<|>|\bAND|\bOR|\bIS|\bNOT|\bBETWEEN|\bIN)\s*$/i.test(condition)) {
        return `${first} condition ends before a required operand.`;
      }
    }
    if (["DATA", "TYPES", "CONSTANTS", "STATICS", "PARAMETERS"].includes(first)
      && /\bTYPE\s*\.\s*$/i.test(text)) {
      return `${first} declaration has TYPE without a type name.`;
    }
    return "";
  }

  const endByStart = new Map([
      ["IF", "ENDIF"], ["CASE", "ENDCASE"], ["TRY", "ENDTRY"], ["DO", "ENDDO"],
      ["WHILE", "ENDWHILE"], ["LOOP", "ENDLOOP"], ["FORM", "ENDFORM"],
      ["METHOD", "ENDMETHOD"], ["CLASS", "ENDCLASS"], ["INTERFACE", "ENDINTERFACE"],
      ["MODULE", "ENDMODULE"], ["FUNCTION", "ENDFUNCTION"], ["SELECT", "ENDSELECT"], ["WITH", "ENDWITH"],
      ["CATCH SYSTEM-EXCEPTIONS", "ENDCATCH"], ["PROVIDE", "ENDPROVIDE"], ["DEFINE", "END-OF-DEFINITION"], ["ON CHANGE OF", "ENDON"], ["AT FIRST", "ENDAT"],
      ["AT LAST", "ENDAT"], ["AT NEW", "ENDAT"], ["AT END OF", "ENDAT"]
    ]);
  const blockTerminators = new Set(endByStart.values());

  function collectBlockDiagnostics(tokens, spans, source, lineStarts, chainItemsBySpan) {
    const stack = [];
    const diagnostics = [];
    const terminatorsByStartOffset = new Map();
    let tokenIndex = 0;
    for (let spanIndex = 0; spanIndex < spans.length; spanIndex += 1) {
      const span = spans[spanIndex];
      while (tokenIndex < tokens.length && (tokens[tokenIndex].offsetStart < span.offsetStart
        || tokens[tokenIndex].kind === "comment")) tokenIndex += 1;
      const token = tokens[tokenIndex];
      if (!token || token.offsetStart >= span.offsetEnd) continue;
      for (const unit of chainItemsBySpan.get(spanIndex) || [span]) {
        const statementText = unit.logicalRaw || unit.raw;
        if (/^\s*[\w/-]+\s*(?:=>|->|(?:\?=|\+=|-=|\*=|\/=|&&=|=)(?!=))/.test(statementText)) continue;
        if (["CLASS", "INTERFACE"].includes(token.upper) && /\bDEFERRED\b/i.test(statementText)) continue;
        if (token.upper === "SELECT" && !isSelectLoopHeader(statementText)) continue;
        if (token.upper === "WITH" && !isWithLoopQuery(extractTopLevelClauseRaw(statementText, ["SELECT"], []))) continue;
        const header = /^(CATCH\s+SYSTEM-EXCEPTIONS|AT\s+(?:FIRST|LAST|NEW|END\s+OF)|ON\s+CHANGE\s+OF)\b/i.exec(statementText.trim());
        const end = endByStart.get(header ? header[1].toUpperCase().replace(/\s+/g, " ") : token.upper);
        if (end) {
          stack.push({ end, span: unit, token });
          continue;
        }
        if (blockTerminators.has(token.upper)) {
          const start = stack[stack.length - 1];
          if (!start || start.end !== token.upper) {
            const location = getSourceLocation(source, unit.offsetStart, lineStarts);
            const endLocation = getSourceLocation(source, unit.offsetEnd, lineStarts);
            diagnostics.push({ code: "UNMATCHED_BLOCK_END", severity: "error", message: `Unexpected ${token.upper} without matching ${start ? start.end : "block start"}.`,
              offsetStart: unit.offsetStart, offsetEnd: unit.offsetEnd, lineStart: location.line, columnStart: location.column,
              lineEnd: endLocation.line, columnEnd: endLocation.column });
          } else {
            const matched = stack.pop();
            terminatorsByStartOffset.set(matched.span.offsetStart, unit);
          }
        }
      }
    }
    for (const open of stack) {
      const location = getSourceLocation(source, open.span.offsetStart, lineStarts);
      const endLocation = getSourceLocation(source, open.span.offsetEnd, lineStarts);
      diagnostics.push({ code: "UNTERMINATED_BLOCK", severity: "error", message: `Block starting here is missing ${open.end}.`,
        offsetStart: open.span.offsetStart, offsetEnd: open.span.offsetEnd, lineStart: location.line, columnStart: location.column,
        lineEnd: endLocation.line, columnEnd: endLocation.column });
    }
    return { diagnostics, terminatorsByStartOffset };
  }

  function isSelectLoopHeader(statementText) {
    // Only outer SQL clauses determine whether ENDSELECT owns a body.
    const outer = [];
    let depth = 0;
    let subqueryDepth = 0;
    for (const token of lexAbapSource(statementText).tokens) {
      if (token.kind === "comment") continue;
      if (depth && token.upper === "SELECT" && !subqueryDepth) subqueryDepth = depth;
      if (!subqueryDepth) outer.push(token.kind === "literal" ? "?" : token.upper);
      if (token.raw === "(") depth++;
      if (token.raw === ")" && depth) depth--;
      if (depth < subqueryDepth) subqueryDepth = 0;
    }
    const text = outer.join(" ");
    if (/\bSELECT\s+SINGLE\b/i.test(text)) return false;
    if (/\b(?:COUNT|SUM|MIN|MAX|AVG)\s*\(/i.test(text) && !/\bGROUP\s+BY\b/i.test(text)) return false;
    if (/\b(?:INTO|APPENDING)\s+(?:CORRESPONDING\s+FIELDS\s+OF\s+)?TABLE\b/i.test(text)
      && !/\bPACKAGE\s+SIZE\b/i.test(text)) return false;
    return true;
  }

  function isWithLoopQuery(mainQuery) {
    return Boolean(mainQuery) && isSelectLoopHeader("SELECT " + mainQuery);
  }

  function objectsToAstNodes(objects, spans, tokens, source, lineStarts,
    spanResolver = createAstSpanResolver(spans, tokens, source), terminatorsByStartOffset = new Map()) {
    const nodes = [];
    for (let index = 0; index < objects.length; index += 1) {
      const object = objects[index];
      const node = objectToAstNode(object, spans, tokens, source, lineStarts, spanResolver, terminatorsByStartOffset);
      if (String(object.objectType || "").toUpperCase() === "IF") {
        while (index + 1 < objects.length && ["ELSEIF", "ELSE"].includes(String(objects[index + 1].objectType || "").toUpperCase())) {
          const branch = objects[++index];
          node.branches.push(objectToAstNode(branch, spans, tokens, source, lineStarts, spanResolver, terminatorsByStartOffset));
          if (String(branch.objectType || "").toUpperCase() === "ELSE") break;
        }
      }
      nodes.push(node);
    }
    return nodes;
  }

  function createAstSpanResolver(spans, tokens, source) {
    const spansByLine = new Map();
    const tokensBySpan = new Map();
    const chainPartsBySpan = new Map();
    let tokenIndex = 0;
    for (let index = 0; index < spans.length; index += 1) {
      const line = spans[index].lineStart;
      if (!spansByLine.has(line)) spansByLine.set(line, []);
      spansByLine.get(line).push(index);
      const sourceTokens = [];
      while (tokenIndex < tokens.length && tokens[tokenIndex].offsetEnd <= spans[index].offsetEnd) {
        const token = tokens[tokenIndex++];
        if (token.kind !== "comment" && token.offsetStart >= spans[index].offsetStart) sourceTokens.push(token);
      }
      tokensBySpan.set(index, sourceTokens);
      const chain = getStatementChainParts(sourceTokens);
      if (chain) chainPartsBySpan.set(index, chain);
    }
    const consumedThrough = new Map();

    return (object) => {
      const line = Number(object && object.lineStart || 0);
      const sameLine = spansByLine.get(line) || [];
      const statementChain = object && (object.statementChain
        || (object.extras && object.extras.statementChain));
      const chainIndex = Number(statementChain && statementChain.index);
      const prefixLine = Number(statementChain && statementChain.prefixLine);
      const objectTokens = lexAbapSource(String(object && object.raw || "")).tokens
        .filter((token) => token.kind !== "comment");
      const segmentIndex = Number(object && object.segmentIndex);
      const preferredIndex = Number.isInteger(segmentIndex) && segmentIndex >= 0 && segmentIndex < sameLine.length
        ? sameLine[segmentIndex] : -1;

      // Expanded chains keep a logical object raw (with the shared prefix),
      // while the detailed AST must point at the physical source item. The
      // lexer has already made quoted/template punctuation opaque, so the
      // chain metadata is safer than matching the logical prefix again.
      if (Number.isInteger(chainIndex) && chainIndex > 0) {
        const chainLineSpans = Number.isInteger(prefixLine) && prefixLine > 0
          ? (spansByLine.get(prefixLine) || []) : sameLine;
        const previous = spans[chainLineSpans[0] - 1];
        const continuation = previous?.lineEnd === prefixLine && previous.lineStart < prefixLine ? 1 : 0;
        const spanIndex = chainLineSpans[segmentIndex - continuation];
        const part = chainPartsBySpan.get(spanIndex)?.parts[chainIndex - 1];
        if (part) {
          const span = spans[spanIndex];
          const start = chainIndex === 1 ? span.offsetStart : part.first.offsetStart;
          const endToken = part.delimiter || part.last;
          const end = endToken.offsetEnd;
          return {
            offsetStart: start,
            offsetEnd: end,
            lineStart: chainIndex === 1 ? span.lineStart : part.first.lineStart,
            lineEnd: endToken.lineEnd,
            raw: source.slice(start, end),
            spanIndex
          };
        }
      }

      const candidates = preferredIndex >= 0
        ? [preferredIndex, ...spans.map((_, index) => index).filter((index) => index !== preferredIndex)]
        : spans.map((_, index) => index);
      for (const spanIndex of candidates) {
        const span = spans[spanIndex];
        const sourceTokens = tokensBySpan.get(spanIndex) || [];
        const searchFrom = consumedThrough.get(spanIndex) || 0;
        const range = findAstTokenRange(sourceTokens, objectTokens, searchFrom);
        if (!range) continue;
        consumedThrough.set(spanIndex, range.endIndex + 1);
        return {
          offsetStart: sourceTokens[range.startIndex].offsetStart,
          offsetEnd: sourceTokens[range.endIndex].offsetEnd,
          lineStart: sourceTokens[range.startIndex].lineStart,
          lineEnd: sourceTokens[range.endIndex].lineEnd,
          raw: source.slice(sourceTokens[range.startIndex].offsetStart, sourceTokens[range.endIndex].offsetEnd),
          spanIndex
        };
      }
      const lineSpanIndex = spans.findIndex((span) => span.lineStart <= line && span.lineEnd >= line);
      return lineSpanIndex >= 0 ? { ...spans[lineSpanIndex], spanIndex: lineSpanIndex } : null;
    };
  }

  function findAstTokenRange(sourceTokens, objectTokens, searchFrom) {
    if (!sourceTokens.length || !objectTokens.length) return null;
    const colon = sourceTokens.findIndex(token => token.raw === ":");
    const hasCommonPrefix = colon > 0 && colon < objectTokens.length
      && sourceTokens.slice(0, colon).every((token, index) => sameAbapToken(token, objectTokens[index]));
    const candidates = hasCommonPrefix ? [objectTokens, objectTokens.slice(colon)] : [objectTokens];
    for (const expected of candidates) {
      if (!expected.length) continue;
      for (let startIndex = searchFrom; startIndex < sourceTokens.length; startIndex += 1) {
        if (!sameAbapToken(sourceTokens[startIndex], expected[0])) continue;
        let sourceIndex = startIndex;
        let expectedIndex = 0;
        let lastMatchedIndex = startIndex;
        while (sourceIndex < sourceTokens.length && expectedIndex < expected.length) {
          if (sameAbapToken(sourceTokens[sourceIndex], expected[expectedIndex])
            || (expected[expectedIndex].raw === "." && sourceTokens[sourceIndex].raw === ",")) {
            lastMatchedIndex = sourceIndex;
            expectedIndex += 1;
            sourceIndex += 1;
          } else if ([",", ":"].includes(sourceTokens[sourceIndex].raw)) {
            sourceIndex += 1;
          } else {
            break;
          }
        }
        if (expectedIndex === expected.length) return { startIndex, endIndex: lastMatchedIndex };
      }
    }
    return null;
  }

  function sameAbapToken(left, right) {
    return String(left && left.upper || left && left.raw || "").toUpperCase()
      === String(right && right.upper || right && right.raw || "").toUpperCase();
  }

  function objectToAstNode(object, spans, tokens, source, lineStarts, spanResolver, terminatorsByStartOffset = new Map()) {
    const objectLine = Number(object && object.lineStart || 0);
    const raw = spanResolver(object);
    const mappedKind = {
      DATA: "Declaration",
      TYPES: "TypeDeclaration",
      CONSTANTS: "ConstantDeclaration",
      FIELD_SYMBOLS: "FieldSymbolDeclaration",
      ASSIGNMENT: "Assignment",
      WRITE: "Write",
      IF: "If",
      ELSEIF: "ElseIf",
      ELSE: "Else",
      LOOP_AT_ITAB: "Loop",
      LOOP: "Loop",
      WHILE: "While",
      READ_TABLE: "ReadTable",
      APPEND: "Append",
      MODIFY_ITAB: "ModifyItab",
      DELETE_ITAB: "DeleteItab",
      SELECT: "Select",
      PERFORM: "Perform",
      FORM: "Form",
      FUNCTION: "Function",
      METHOD: "Method",
      CLASS: "Class"
    }[String(object && object.objectType || "").toUpperCase()]
      || String(object && object.objectType || "Unknown").toLowerCase().replace(/(^|_)([a-z])/g, (_, p, c) => c.toUpperCase());
    const start = raw ? raw.offsetStart : sourceOffsetForLine(source, objectLine);
    const end = raw ? raw.offsetEnd : start;
    const location = getSourceLocation(source, start, lineStarts);
    const endLocation = getSourceLocation(source, end, lineStarts);
    const node = {
      kind: mappedKind,
      family: getAstFamily(object && object.objectType),
      offsetStart: start,
      offsetEnd: end,
      lineStart: location.line,
      columnStart: location.column,
      lineEnd: endLocation.line,
      columnEnd: endLocation.column,
      raw: raw ? source.slice(raw.offsetStart, raw.offsetEnd) : String(object && object.raw || ""),
      children: objectsToAstNodes(object && Array.isArray(object.children) ? object.children : [], spans, tokens, source, lineStarts, spanResolver, terminatorsByStartOffset),
      branches: []
    };
    const expressionText = object && object.values && object.values.expr && object.values.expr.value;
    const conditionText = object && object.values && object.values.condition && object.values.condition.value
      || findStringProperty(object && object.extras, "conditionRaw");
    if (expressionText) node.expression = parseExpressionTree(expressionText);
    if (conditionText) node.condition = parseExpressionTree(conditionText);
    const pairedTerminator = terminatorsByStartOffset.get(start);
    if (pairedTerminator) {
      node.terminator = { kind: String(object.block && object.block.endKeyword || "ENDSELECT").toUpperCase(),
        offsetStart: pairedTerminator.offsetStart, offsetEnd: pairedTerminator.offsetEnd, raw: pairedTerminator.raw };
    } else if (object && object.block && object.block.endKeyword
      && !(String(object.objectType || "").toUpperCase() === "CLASS" && /\bDEFERRED\b/i.test(object.raw || ""))) {
      const endRaw = String(object.block.endRaw || "").trim().toUpperCase();
      if (endRaw) {
        const terminatorSpan = spans.find((span) => span.lineStart >= objectLine && span.raw.trim().toUpperCase() === endRaw);
        if (terminatorSpan) node.terminator = { kind: object.block.endKeyword,
          offsetStart: terminatorSpan.offsetStart, offsetEnd: terminatorSpan.offsetEnd, raw: terminatorSpan.raw };
      }
    }
    return node;
  }

  function groupSelectLoopNodes(nodes, terminatorsByStartOffset) {
    for (const node of nodes) {
      node.children = groupSelectLoopNodes(node.children || [], terminatorsByStartOffset);
      node.branches = (node.branches || []).map((branch) => ({
        ...branch, children: groupSelectLoopNodes(branch.children || [], terminatorsByStartOffset)
      }));
    }
    const roots = [];
    const stack = [];
    const append = (node) => (stack.length ? stack[stack.length - 1].body : roots).push(node);
    for (const node of nodes) {
      if (node.kind === "Select" && terminatorsByStartOffset.has(node.offsetStart)) {
        append(node);
        stack.push({ node, body: [] });
        continue;
      }
      const active = stack[stack.length - 1];
      if (node.kind === "Endselect" && active
        && terminatorsByStartOffset.get(active.node.offsetStart).offsetStart === node.offsetStart) {
        active.node.children.push(...active.body);
        active.node.terminator = { kind: "ENDSELECT", offsetStart: node.offsetStart,
          offsetEnd: node.offsetEnd, raw: node.raw };
        stack.pop();
        continue;
      }
      append(node);
    }
    return roots;
  }

  function getAstFamily(objectType) {
    const kind = String(objectType || "").toUpperCase();
    if (["DATA", "TYPES", "CONSTANTS", "RANGES", "STATICS", "PARAMETERS", "SELECT-OPTIONS", "FIELD-SYMBOLS", "CLASS-DATA", "METHODS", "CLASS-METHODS", "TABLES", "CLASS", "INTERFACE", "PUBLIC_SECTION", "PRIVATE_SECTION", "PROTECTED_SECTION"].includes(kind)) return "declarations";
    if (["IF", "ELSEIF", "ELSE", "CASE", "WHEN", "TRY", "CATCH", "CLEANUP", "DO", "WHILE", "LOOP", "LOOP_AT_ITAB", "EXIT", "CHECK", "CONTINUE", "RETURN"].includes(kind)) return "control-flow";
    if (["APPEND", "INSERT_ITAB", "MODIFY_ITAB", "DELETE_ITAB", "READ_TABLE", "SORT_ITAB", "COLLECT"].includes(kind)) return "internal-tables";
    if (["SELECT", "DELETE_SQL", "INSERT_SQL", "MODIFY_SQL", "UPDATE_SQL", "DELETE_AMBIGUOUS", "MODIFY_AMBIGUOUS", "OPEN_CURSOR", "FETCH", "CLOSE_CURSOR"].includes(kind)) return "database-sql";
    if (["FORM", "FUNCTION", "PERFORM", "METHOD", "CALL_METHOD", "CALL_FUNCTION", "CALL_TRANSACTION", "SUBMIT", "CALL_SCREEN", "SET_SCREEN", "LEAVE_SCREEN", "MODULE"].includes(kind)) return "calls-and-procedures";
    if (["ASSIGN", "UNASSIGN", "CREATE_DATA", "CREATE_OBJECT", "GET_REFERENCE", "FREE"].includes(kind)) return "dynamic-data";
    if (["CONCATENATE", "SPLIT", "CONDENSE", "REPLACE", "SHIFT", "TRANSLATE", "FIND"].includes(kind)) return "string-processing";
    if (["OPEN_DATASET", "READ_DATASET", "TRANSFER", "CLOSE_DATASET"].includes(kind)) return "dataset-io";
    return "statements";
  }

  function findStringProperty(value, propertyName) {
    if (!value || typeof value !== "object") return "";
    if (typeof value[propertyName] === "string") return value[propertyName];
    for (const child of Object.values(value)) {
      const found = findStringProperty(child, propertyName);
      if (found) return found;
    }
    return "";
  }

  function parseExpressionTree(expressionText) {
    const tokens = lexAbapSource(String(expressionText || "")).tokens
      .filter((token) => token.kind !== "comment" && token.kind !== "pragma" && token.kind !== "period");
    let index = 0;
    const operatorPrecedence = new Map([
      ["EQUIV", 1], ["OR", 2], ["AND", 3], ["=", 4], ["==", 4], ["<>", 4], ["<", 4], [">", 4],
      ["<=", 4], [">=", 4], ["IS", 4], ["BETWEEN", 4], ["NOT", 4], ["IN", 4], ["CP", 4], ["NP", 4],
      ["CO", 4], ["CN", 4], ["CA", 4], ["NA", 4], ["LIKE", 4], ["?=", 4], ["&&", 5], ["+", 5],
      ["-", 5], ["*", 6], ["/", 6], ["DIV", 6], ["MOD", 6]
    ]);
    const current = () => tokens[index];
    const consume = () => tokens[index++];
    const precedence = (token) => operatorPrecedence.get(token ? token.upper : "") || 0;

    function primary() {
      const token = current();
      if (!token) return null;
      if (["NOT", "+", "-"].includes(token.upper)) {
        consume();
        return { kind: "UnaryExpression", operator: token.upper, argument: parse(7) };
      }
      if (token.raw === "(") {
        consume();
        const expression = parse(1);
        if (current() && current().raw === ")") consume();
        return { kind: "GroupExpression", expression };
      }
      consume();
      if (["literal", "template", "number"].includes(token.kind)) return { kind: "Literal", value: token.raw };
      return { kind: "Identifier", name: token.raw };
    }

    function parse(minimum) {
      let left = primary();
      while (current() && precedence(current()) >= minimum) {
        const operator = consume().upper;
        const level = operatorPrecedence.get(operator);
        if (operator === "IS") {
          const negated = current() && current().upper === "NOT";
          if (negated) consume();
          const predicate = current() ? consume().upper : "";
          left = { kind: "PredicateExpression", predicate, negated, operand: left };
          continue;
        }
        if (operator === "BETWEEN" || (operator === "NOT" && current() && current().upper === "BETWEEN")) {
          const negated = operator === "NOT";
          if (negated) consume();
          const lower = parse(level + 1);
          if (current() && current().upper === "AND") consume();
          const upper = parse(level + 1);
          left = { kind: "RangePredicate", negated, operand: left, lower, upper };
          continue;
        }
        const right = parse(level + 1);
        const logical = ["AND", "OR", "EQUIV"].includes(operator);
        left = { kind: logical ? "LogicalExpression" : "BinaryExpression", operator, left, right };
      }
      return left;
    }

    return parse(1);
  }

  function sourceOffsetForLine(source, line) {
    if (!line || line <= 1) return 0;
    let offset = 0;
    for (let current = 1; current < line && offset < source.length; current += 1) {
      const newline = source.indexOf("\n", offset);
      if (newline < 0) return source.length;
      offset = newline + 1;
    }
    return offset;
  }

  function buildLineStarts(source) {
    const starts = [0];
    for (let index = 0; index < source.length; index += 1) {
      if (source[index] === "\n") starts.push(index + 1);
    }
    return starts;
  }

  function getSourceLocation(source, offset, lineStarts = buildLineStarts(source)) {
    const bounded = Math.max(0, Math.min(source.length, offset));
    let low = 0;
    let high = lineStarts.length;
    while (low + 1 < high) {
      const middle = Math.floor((low + high) / 2);
      if (lineStarts[middle] <= bounded) low = middle;
      else high = middle;
    }
    return { line: low + 1, column: bounded - lineStarts[low] + 1 };
  }

  function lexAbapSource(sourceText) {
    const source = String(sourceText || "");
    const lineStarts = buildLineStarts(source);
    const tokens = [];
    const diagnostics = [];
    let index = 0;
    let nativeSqlMode = false;
    let nativeSqlPending = false;

    const emit = (kind, start, end) => {
      const startLocation = getSourceLocation(source, start, lineStarts);
      const endLocation = getSourceLocation(source, end, lineStarts);
      const raw = source.slice(start, end);
      tokens.push({
        kind, raw, upper: raw.toUpperCase(), offsetStart: start, offsetEnd: end,
        lineStart: startLocation.line, columnStart: startLocation.column,
        lineEnd: endLocation.line, columnEnd: endLocation.column
      });
    };

    while (index < source.length) {
      const char = source[index];
      if (/\s/.test(char)) { index += 1; continue; }
      const linePrefix = source.slice(source.lastIndexOf("\n", index - 1) + 1, index);
      if (!nativeSqlMode && char === "*" && !linePrefix.trim()) {
        const end = source.indexOf("\n", index);
        const finish = end < 0 ? source.length : end;
        emit("comment", index, finish); index = finish; continue;
      }
      if (!nativeSqlMode && char === '"') {
        const end = source.indexOf("\n", index);
        const finish = end < 0 ? source.length : end;
        emit("comment", index, finish); index = finish; continue;
      }
      if (char === "'" || char === "`") {
        const start = index++;
        let closed = false;
        while (index < source.length) {
          if (source[index] === "\n" || source[index] === "\r") break;
          if (source[index] === char) {
            if (source[index + 1] === char) { index += 2; continue; }
            index += 1; closed = true; break;
          }
          index += 1;
        }
        emit("literal", start, index);
        if (!closed) tokens[tokens.length - 1].unterminated = true;
        if (!closed) diagnostics.push(makeLexDiagnostic("UNTERMINATED_LITERAL", "Unterminated text literal.", source, start, index, lineStarts));
        continue;
      }
      if (char === "|") {
        const start = index;
        const template = scanAbapStringTemplate(source, start);
        index = template.end;
        emit("template", start, index);
        if (!template.closed) diagnostics.push(makeLexDiagnostic("UNTERMINATED_TEMPLATE", "Unterminated string template.", source, start, index, lineStarts));
        continue;
      }
      if (char === "#" && source[index + 1] === "#") {
        const start = index; index += 2;
        while (index < source.length && /[A-Za-z0-9_]/.test(source[index])) index += 1;
        emit("pragma", start, index); continue;
      }
      if (/\d/.test(char)) {
        const start = index++;
        while (index < source.length && /[\d_]/.test(source[index])) index += 1;
        if (source[index] === "." && /\d/.test(source[index + 1] || "")) {
          index += 1; while (index < source.length && /[\d_]/.test(source[index])) index += 1;
        }
        emit("number", start, index); continue;
      }
      if (char === "<") {
        const close = source.indexOf(">", index + 1);
        if (close > index + 1 && /^[A-Za-z_][A-Za-z0-9_]*$/.test(source.slice(index + 1, close))) {
          const start = index;
          index = close + 1;
          while (source[index] === "-" && /[A-Za-z_]/.test(source[index + 1] || "")) {
            index += 2;
            while (index < source.length && /[A-Za-z0-9_]/.test(source[index])) index++;
          }
          emit("identifier", start, index);
          continue;
        }
      }
      if (/[A-Za-z_]/.test(char)) {
        const start = index++;
        while (index < source.length && /[A-Za-z0-9_~\/\\-]/.test(source[index])) index += 1;
        const word = source.slice(start, index).toUpperCase();
        emit("identifier", start, index);
        if (nativeSqlPending && word === "SQL") {
          nativeSqlMode = true;
          nativeSqlPending = false;
        } else if (!nativeSqlMode && word === "EXEC" && /^\s+SQL\b/i.test(source.slice(index))) {
          nativeSqlPending = true;
        } else if (nativeSqlMode && word === "ENDEXEC") {
          nativeSqlMode = false;
        }
        continue;
      }
      const start = index;
      const multi = ["->*", "->", "=>", "<=", ">=", "<>", "==", "&&=", "&&", "+=", "-=", "*=", "/="]
        .find((operator) => source.startsWith(operator, index));
      if (multi) index += multi.length;
      else index += 1;
      const raw = source.slice(start, index);
      const kind = raw === "." ? "period" : /^[(),:]$/.test(raw) ? "punctuation" : "operator";
      emit(kind, start, index);
    }
    return { tokens, diagnostics };
  }

  function makeLexDiagnostic(code, message, source, start, end, lineStarts = buildLineStarts(source)) {
    const startLocation = getSourceLocation(source, start, lineStarts);
    const endLocation = getSourceLocation(source, end, lineStarts);
    return { code, severity: "error", message, offsetStart: start, offsetEnd: end,
      lineStart: startLocation.line, columnStart: startLocation.column,
      lineEnd: endLocation.line, columnEnd: endLocation.column };
  }

  function splitStatements(tokens, sourceText) {
    const source = String(sourceText || "");
    const lineStarts = buildLineStarts(source);
    const result = [];
    let startToken = null;
    let previousToken = null;
    let nesting = 0;
    let nativeSqlMode = false;
    let nativeSqlEndPending = false;
    for (let tokenIndex = 0; tokenIndex < tokens.length; tokenIndex += 1) {
      const token = tokens[tokenIndex];
      if (token.kind === "comment") continue;
      if (nativeSqlEndPending && token.raw !== ".") {
        result.push({ offsetStart: startToken.offsetStart, offsetEnd: previousToken.offsetEnd,
          lineStart: startToken.lineStart, lineEnd: previousToken.lineEnd,
          raw: source.slice(startToken.offsetStart, previousToken.offsetEnd) });
        startToken = null;
        nativeSqlEndPending = false;
        nesting = 0;
      }
      if (startToken && previousToken && previousToken.unterminated && token.lineStart > previousToken.lineEnd) {
        result.push({ offsetStart: startToken.offsetStart, offsetEnd: previousToken.offsetEnd,
          lineStart: startToken.lineStart, lineEnd: previousToken.lineEnd,
          raw: source.slice(startToken.offsetStart, previousToken.offsetEnd) });
        startToken = null;
        nesting = 0;
      }
      if (!startToken) startToken = token;
      if (!nativeSqlMode && token.upper === "EXEC" && tokens[tokenIndex + 1] && tokens[tokenIndex + 1].upper === "SQL") {
        nativeSqlMode = true;
      }
      if (token.raw === "(" || token.raw === "{") nesting += 1;
      if (token.raw === ")" || token.raw === "}") nesting = Math.max(0, nesting - 1);
      if (nativeSqlMode && token.upper === "ENDEXEC") {
        nativeSqlMode = false;
        nativeSqlEndPending = true;
      }
      if (token.kind === "period" && nesting === 0 && !nativeSqlMode) {
        if (nativeSqlEndPending) {
          const loc = getSourceLocation(source, token.offsetEnd, lineStarts);
          result.push({ offsetStart: startToken.offsetStart, offsetEnd: token.offsetEnd,
            lineStart: startToken.lineStart, lineEnd: loc.line,
            raw: source.slice(startToken.offsetStart, token.offsetEnd) });
          startToken = null;
          nativeSqlEndPending = false;
          previousToken = token;
          continue;
        }
        const loc = getSourceLocation(source, token.offsetEnd, lineStarts);
        result.push({ offsetStart: startToken.offsetStart, offsetEnd: token.offsetEnd,
          lineStart: startToken.lineStart, lineEnd: loc.line,
          raw: source.slice(startToken.offsetStart, token.offsetEnd) });
        startToken = null;
      }
      previousToken = token;
    }
    if (startToken) {
      const last = tokens.filter((token) => token.kind !== "comment").at(-1);
      const loc = getSourceLocation(source, last ? last.offsetEnd : startToken.offsetEnd, lineStarts);
      result.push({ offsetStart: startToken.offsetStart, offsetEnd: last ? last.offsetEnd : startToken.offsetEnd,
        lineStart: startToken.lineStart, lineEnd: loc.line,
        raw: source.slice(startToken.offsetStart, last ? last.offsetEnd : startToken.offsetEnd) });
    }
    return result;
  }

  function pickPreferredStatementComment(statementBuffer) {
    if (!statementBuffer || typeof statementBuffer !== "object") {
      return "";
    }

    const lineEntries = Array.isArray(statementBuffer.lineEntries) ? statementBuffer.lineEntries : [];
    for (const entry of lineEntries) {
      const inline = entry && typeof entry.comment === "string" ? entry.comment.trim() : "";
      if (inline) {
        return inline;
      }
    }

    const raw = Array.isArray(statementBuffer.rawParts)
      ? statementBuffer.rawParts.join(" ").replace(/\s+/g, " ").trim()
      : "";
    if (/^[A-Za-z][A-Za-z0-9-]*\s*:/i.test(raw)) {
      return "";
    }

    const leading = Array.isArray(statementBuffer.leadingCommentLines) ? statementBuffer.leadingCommentLines : [];
    if (leading.length !== 1) {
      return "";
    }

    const candidate = leading[0];
    const text = candidate && typeof candidate.text === "string" ? candidate.text.trim() : "";
    const line = candidate ? Number(candidate.line || 0) || 0 : 0;
    const lineStart = Number(statementBuffer.lineStart || 0) || 0;

    if (!text || !lineStart || line !== lineStart - 1) {
      return "";
    }

    return text;
  }

  function collectStatements(lines) {
    const statements = [];
    let current = null;
    let pendingComments = [];
    let nativeSqlBlock = false;

    function createStatementBuffer(lineNumber) {
      const leadingCommentLines = pendingComments.slice();
      const leadingComments = leadingCommentLines
        .map((entry) => (entry && typeof entry.text === "string" ? entry.text : ""))
        .filter(Boolean);

      pendingComments = [];
      return {
        lineStart: lineNumber,
        rawParts: [],
        comments: leadingComments.slice(),
        leadingComments,
        leadingCommentLines,
        lineEntries: []
      };
    }

    function finalizeCurrentStatement() {
      if (!current) {
        return;
      }

      const raw = current.rawParts.join(" ").trim();
      if (!raw) {
        current = null;
        return;
      }

      const commentText = pickPreferredStatementComment(current);
      const firstEntry = current.lineEntries.length ? current.lineEntries[0] : null;
      const segmentIndex = firstEntry && Number.isFinite(Number(firstEntry.segmentIndex))
        ? Math.max(0, Math.floor(Number(firstEntry.segmentIndex)))
        : null;
      const statement = {
        lineStart: current.lineStart,
        raw,
        comment: commentText,
        commentLines: current.comments.filter(Boolean),
        leadingComments: current.leadingComments ? current.leadingComments.slice() : [],
        lineEntries: current.lineEntries.slice()
      };
      if (segmentIndex !== null) {
        statement.segmentIndex = segmentIndex;
      }
      statements.push(statement);

      current = null;
    }

    function splitCodeIntoStatementSegments(codeText, initialState = null) {
      const source = String(codeText || "");
      const segments = [];
      let inSingleQuote = Boolean(initialState && initialState.inSingleQuote);
      let inPipe = Boolean(initialState && initialState.inPipe);
      let inBacktick = Boolean(initialState && initialState.inBacktick);
      let segmentStart = 0;

      for (let index = 0; index < source.length; index += 1) {
        const char = source[index];
        const next = index + 1 < source.length ? source[index + 1] : "";
        const prev = index > 0 ? source[index - 1] : "";

        if (inPipe && char === "\\") { index += 1; continue; }
        if (char === "'" && !inPipe && !inBacktick) {
          if (inSingleQuote && next === "'") {
            index += 1;
            continue;
          }
          inSingleQuote = !inSingleQuote;
          continue;
        }

        if (char === "|" && !inSingleQuote && !inBacktick) {
          if (inPipe && next === "|") {
            index += 1;
            continue;
          }
          inPipe = !inPipe;
          continue;
        }

        if (char === "`" && !inSingleQuote && !inPipe) {
          if (inBacktick && next === "`") {
            index += 1;
            continue;
          }
          inBacktick = !inBacktick;
          continue;
        }

        if (char !== "." || inSingleQuote || inPipe || inBacktick) {
          continue;
        }

        if (/\d/.test(prev) && /\d/.test(next)) {
          continue;
        }

        const statementText = source.slice(segmentStart, index + 1).trim();
        if (statementText) {
          segments.push({ code: statementText, start: source.indexOf(statementText, segmentStart), terminated: true });
        }
        segmentStart = index + 1;
      }

      const trailing = source.slice(segmentStart).trim();
      if (trailing) {
        segments.push({ code: trailing, start: source.indexOf(trailing, segmentStart), terminated: inSingleQuote || inBacktick });
      }

      segments.literalState = { inSingleQuote, inPipe, inBacktick };
      return segments;
    }

    for (let index = 0; index < lines.length; index += 1) {
      const lineNumber = index + 1;
      const rawLine = lines[index];
      const trimmed = rawLine.trim();

      if (nativeSqlBlock) {
        if (!current) {
          current = createStatementBuffer(lineNumber);
        }
        const nativeSqlRaw = String(rawLine || "").trim();
        const nativeSqlEnd = nativeSqlRaw.match(/^ENDEXEC\s*\.?\s*(?:".*)?$/i);
        const nativeSqlCode = nativeSqlEnd
          ? nativeSqlRaw.replace(/\s+".*$/s, "").trim()
          : nativeSqlRaw;
        current.rawParts.push(nativeSqlCode);
        current.lineEntries.push({
          line: lineNumber,
          code: nativeSqlCode,
          comment: nativeSqlEnd ? nativeSqlRaw.slice(nativeSqlCode.length).trim() : "",
          segmentIndex: 0
        });
        if (/^ENDEXEC\s*\.?\s*$/i.test(nativeSqlCode)) {
          finalizeCurrentStatement();
          nativeSqlBlock = false;
        }
        continue;
      }

      if (!trimmed) {
        if (!current) {
          pendingComments = [];
        }
        continue;
      }

      if (isCommentLine(trimmed)) {
        const commentText = normalizeComment(trimmed);
        if (commentText) {
          if (current) {
            current.comments.push(commentText);
            current.lineEntries.push({
              line: lineNumber,
              code: "",
              comment: "",
              commentOnlyText: commentText,
              isCommentOnly: true
            });
          } else {
            pendingComments.push({ line: lineNumber, text: commentText });
          }
        } else if (!current) {
          // Decorative comment-only lines behave like blank separators.
          pendingComments = [];
        }
        continue;
      }

      let regularLine = rawLine;
      const rawCode = String(rawLine || "").trim();
      if (/^EXEC\s+SQL\b/i.test(rawCode)) {
        if (current) {
          finalizeCurrentStatement();
        }
        const endOffset = findNativeSqlEndOffset(rawCode);
        if (endOffset >= 0) {
          const nativeSqlRaw = rawCode.slice(0, endOffset).trim();
          current = createStatementBuffer(lineNumber);
          current.rawParts.push(nativeSqlRaw);
          current.lineEntries.push({
            line: lineNumber,
            code: nativeSqlRaw,
            comment: "",
            segmentIndex: 0
          });
          finalizeCurrentStatement();
          regularLine = rawLine.slice(rawLine.indexOf(rawCode) + endOffset);
          if (!regularLine.trim()) {
            continue;
          }
        } else {
          current = createStatementBuffer(lineNumber);
          current.rawParts.push(rawCode);
          current.lineEntries.push({
            line: lineNumber,
            code: rawCode,
            comment: "",
            segmentIndex: 0
          });
          nativeSqlBlock = true;
          continue;
        }
      }
      const { code, comment } = splitCodeAndInlineComment(regularLine);
      const literalState = current && current.literalState ? current.literalState : null;
      const segments = splitCodeIntoStatementSegments(code, literalState);

      if (!segments.length) {
        if (comment) {
          pendingComments.push({ line: lineNumber, text: comment });
        } else if (!current) {
          // Decorative inline-only comment (e.g. `"----"`) is treated as blank.
          pendingComments = [];
        }
        continue;
      }

      for (let segmentIndex = 0; segmentIndex < segments.length; segmentIndex += 1) {
        const segment = segments[segmentIndex];
        const codeTrim = String(segment && segment.code ? segment.code : "").trim();
        if (!codeTrim) {
          continue;
        }

        if (!current) {
          current = createStatementBuffer(lineNumber);
        }
        current.literalState = segments.literalState || { inSingleQuote: false, inPipe: false, inBacktick: false };

        const entryComment = segmentIndex === (segments.length - 1) ? comment : "";
        current.rawParts.push(codeTrim);
        if (entryComment) {
          current.comments.push(entryComment);
        }
        current.lineEntries.push({
          line: lineNumber,
          code: codeTrim,
          columnStart: rawLine.length - regularLine.length + segment.start + 1,
          comment: entryComment || "",
          segmentIndex: segmentIndex
        });

        if (segment.terminated) {
          finalizeCurrentStatement();
        }
      }
    }

    return statements;
  }

  function findNativeSqlEndOffset(text) {
    const source = String(text || "");
    let quote = "";
    for (let index = 0; index < source.length; index += 1) {
      const char = source[index];
      if (quote) {
        if (char === quote) {
          if (source[index + 1] === quote) {
            index += 1;
          } else {
            quote = "";
          }
        }
        continue;
      }
      if (char === "'" || char === "`" || char === "|") {
        quote = char;
        continue;
      }
      if (!/^ENDEXEC\b/i.test(source.slice(index))) {
        continue;
      }
      const after = source.slice(index + "ENDEXEC".length);
      if (/^\s*\./i.test(after)) {
        const period = after.match(/^\s*\./)[0].length;
        return index + "ENDEXEC".length + period;
      }
    }
    return -1;
  }

  function isCommentLine(trimmedLine) {
    return trimmedLine.startsWith("*") || trimmedLine.startsWith('"');
  }

  function normalizeComment(trimmedLine) {
    const normalizeText = (text) => {
      const trimmed = String(text || "").trim();
      if (!trimmed) {
        return "";
      }

      // Treat separator-only comment content as empty.
      if (
        !/[A-Za-z0-9\u00C0-\u024F\u1E00-\u1EFF]/.test(trimmed) &&
        /^[\s*&\-_=~#|\\/.:;,+(){}\[\]<>]+$/.test(trimmed)
      ) {
        return "";
      }

      return trimmed;
    };

    if (trimmedLine.startsWith("*") || trimmedLine.startsWith('"')) {
      return normalizeText(trimmedLine.slice(1));
    }
    return normalizeText(trimmedLine);
  }

  function splitCodeAndInlineComment(line) {
    const text = String(line || "");
    let inSingleQuote = false;
    let inPipe = false;
    let inBacktick = false;

    for (let index = 0; index < text.length; index += 1) {
      const char = text[index];
      const next = index + 1 < text.length ? text[index + 1] : "";

      if (inPipe && char === "\\") { index += 1; continue; }
      if (char === "'" && !inPipe && !inBacktick) {
        if (inSingleQuote && next === "'") {
          index += 1;
          continue;
        }
        inSingleQuote = !inSingleQuote;
        continue;
      }

      if (char === "|" && !inSingleQuote && !inBacktick) {
        if (inPipe && next === "|") {
          index += 1;
          continue;
        }
        inPipe = !inPipe;
        continue;
      }

      if (char === "`" && !inSingleQuote && !inPipe) {
        if (inBacktick && next === "`") {
          index += 1;
          continue;
        }
        inBacktick = !inBacktick;
        continue;
      }

      if (char === '"' && !inSingleQuote && !inPipe && !inBacktick) {
        const code = text.slice(0, index);
        const comment = normalizeComment(text.slice(index + 1));
        return { code, comment };
      }
    }

    return { code: text, comment: "" };
  }

  const projectStatementGrammar = [
    ["PUBLIC SECTION", "PUBLIC_SECTION"], ["PRIVATE SECTION", "PRIVATE_SECTION"], ["PROTECTED SECTION", "PROTECTED_SECTION"],
    ["CLASS-EVENTS", "CLASS_EVENTS"], ["SELECTION-SCREEN", "SELECTION_SCREEN"], ["MOVE-CORRESPONDING", "MOVE-CORRESPONDING"],
    ["CALL TRANSACTION", "CALL_TRANSACTION"], ["AT SELECTION-SCREEN", "AT_SELECTION_SCREEN"],
    ["START-OF-SELECTION", "START_OF_SELECTION"], ["END-OF-SELECTION", "END_OF_SELECTION"],
    ["LOAD-OF-PROGRAM", "LOAD_OF_PROGRAM"], ["TOP-OF-PAGE", "TOP_OF_PAGE"], ["END-OF-PAGE", "END_OF_PAGE"],
    ["AUTHORITY-CHECK", "AUTHORITY_CHECK"], ["OPEN CURSOR", "OPEN_CURSOR"], ["CLOSE CURSOR", "CLOSE_CURSOR"],
    ["GET REFERENCE", "GET_REFERENCE"], ["CREATE OBJECT", "CREATE_OBJECT"], ["CREATE DATA", "CREATE_DATA"],
    ["OPEN DATASET", "OPEN_DATASET"], ["CLOSE DATASET", "CLOSE_DATASET"], ["READ DATASET", "READ_DATASET"],
    ["RAISE EXCEPTION", "RAISE_EXCEPTION"], ["RAISE EVENT", "RAISE_EVENT"], ["SET HANDLER", "SET_HANDLER"],
    ["CALL SCREEN", "CALL_SCREEN"], ["LEAVE SCREEN", "LEAVE_SCREEN"], ["SET SCREEN", "SET_SCREEN"],
    ["DESCRIBE TABLE", "DESCRIBE_TABLE"], ["COMMIT WORK", "COMMIT_WORK"], ["ROLLBACK WORK", "ROLLBACK_WORK"],
    ["ENDSELECT", "ENDSELECT"], ["ENDMODULE", "ENDMODULE"], ["INITIALIZATION", "INITIALIZATION"],
    ["START-OF-SELECTION", "START_OF_SELECTION"], ["END-OF-SELECTION", "END_OF_SELECTION"],
    ["INCLUDE", "INCLUDE"], ["REPORT", "REPORT"], ["TABLES", "TABLES"], ["RANGES", "RANGES"],
    ["STATICS", "STATICS"], ["MOVE", "MOVE"], ["EVENTS", "EVENTS"],
    ["MODULE", "MODULE", "ENDMODULE"], ["ASSERT", "ASSERT"], ["RETURN", "RETURN"], ["CONTINUE", "CONTINUE"], ["NEW", "NEW"],
    ["CHECK", "CHECK"], ["EXIT", "EXIT"], ["AUTHORITY-CHECK", "AUTHORITY_CHECK"],
    ["FETCH", "FETCH"], ["TRANSFER", "TRANSFER"], ["COLLECT", "COLLECT"], ["REFRESH", "REFRESH"], ["ASSIGN", "ASSIGN"],
    ["UNASSIGN", "UNASSIGN"], ["FREE", "FREE"], ["CONDENSE", "CONDENSE"],
    ["SPLIT", "SPLIT"], ["SHIFT", "SHIFT"], ["TRANSLATE", "TRANSLATE"], ["FIND", "FIND"],
    ["REPLACE", "REPLACE"], ["CONCATENATE", "CONCATENATE"], ["ULINE", "ULINE"], ["SKIP", "SKIP"], ["SUBMIT", "SUBMIT"],
    ["WHILE", "WHILE", "ENDWHILE"], ["INTERFACE", "INTERFACE", "ENDINTERFACE"],
    ["FUNCTION", "FUNCTION", "ENDFUNCTION"], ["PROVIDE", "PROVIDE", "ENDPROVIDE"],
    ["CATCH SYSTEM-EXCEPTIONS", "CATCH_SYSTEM_EXCEPTIONS", "ENDCATCH"],
    ["ON CHANGE OF", "ON_CHANGE_OF", "ENDON"], ["AT FIRST", "AT_FIRST", "ENDAT"],
    ["AT LAST", "AT_LAST", "ENDAT"], ["AT NEW", "AT_NEW", "ENDAT"], ["AT END OF", "AT_END_OF", "ENDAT"]
  ].map(([phrase, object, endKeyword]) => ({ phrase, object, endKeyword: endKeyword || "" }));

  // Leaf statements with no specialized operand model keep their complete SAP
  // operand text in values.raw, including nested expressions and separators.
  const sourceStatementPhrases = [
    "GET TIME STAMP", "GET TIME", "GET RUN TIME", "GET DATASET", "SET DATASET", "DELETE DATASET", "TRUNCATE DATASET",
    "SET RUN TIME ANALYZER", "SET RUN TIME CLOCK", "SET UPDATE TASK LOCAL", "GET PARAMETER", "SET PARAMETER",
    "GET LOCALE", "SET LOCALE", "SET COUNTRY", "SET LANGUAGE", "SET USER-COMMAND", "GET CURSOR", "SET CURSOR",
    "GET PF-STATUS", "SET PF-STATUS", "SET TITLEBAR", "SET HOLD DATA", "SUPPRESS DIALOG", "REFRESH CONTROL",
    "GET BIT", "SET BIT", "CONVERT TEXT", "CONVERT INTO UTCLONG", "CONVERT UTCLONG", "CONVERT INTO TIME STAMP",
    "CONVERT TIME STAMP", "CONVERT INVERTED-DATE", "CONVERT DATE", "GET BADI", "CALL BADI", "CALL TRANSFORMATION",
    "CALL DATABASE PROCEDURE", "GET PROPERTY", "SET PROPERTY", "FREE OBJECT", "FREE MEMORY",
    "IMPORT DIRECTORY", "IMPORT", "EXPORT", "COMMIT CONNECTION", "ROLLBACK CONNECTION", "COMMIT ENTITIES",
    "ROLLBACK ENTITIES", "GET PERMISSIONS", "SET LOCKS", "SET ASSOCIATION", "WAIT UP TO", "WAIT FOR",
    "LEAVE TO TRANSACTION", "LEAVE TO SCREEN", "LEAVE PROGRAM", "LEAVE TO LIST-PROCESSING", "LEAVE LIST-PROCESSING",
    "DESCRIBE DISTANCE", "DESCRIBE FIELD", "DESCRIBE LIST", "READ LINE", "MODIFY LINE", "READ REPORT",
    "INSERT REPORT", "DELETE REPORT", "GENERATE REPORT", "LOAD REPORT", "GENERATE SUBROUTINE POOL",
    "READ TEXTPOOL", "INSERT TEXTPOOL", "DELETE TEXTPOOL", "DELETE DYNPRO", "GENERATE DYNPRO",
    "SET MARGIN", "SET BLANK LINES", "SET LEFT SCROLL-BOUNDARY", "SET EXTENDED CHECK",
    "SCROLL LIST", "HIDE", "FORMAT", "POSITION", "RESERVE", "NEW-PAGE", "NEW-LINE", "PRINT-CONTROL",
    "AT LINE-SELECTION", "AT USER-COMMAND", "ALIASES", "INTERFACES", "NODES", "TYPE-POOLS", "FIELD-GROUPS",
    "CLASS-POOL", "FUNCTION-POOL", "INTERFACE-POOL", "TYPE-POOL", "PROGRAM", "CONTROLS", "INFOTYPES",
    "SYNTAX-CHECK", "SYNTAX-TRACE", "LOG-POINT", "BREAK-POINT", "RESUME", "STOP", "REJECT", "SUM",
    "RAISE RESUMABLE EXCEPTION", "RAISE ENTITY EVENT", "RAISE SHORTDUMP", "CALL SELECTION-SCREEN",
    "CONVERT KEY OF", "SET FLAGS", "SET NAMES", "RETRY", "WINDOW", "EXTRACT", "LOCAL", "BACK", "CONTEXTS", "SUPPLY", "DEMAND", "EDITOR-CALL",
    "OVERLAY", "SEARCH", "UNPACK", "PACK", "COMPUTE", "ADD", "SUBTRACT", "MULTIPLY", "DIVIDE",
    "ADD-CORRESPONDING", "SUBTRACT-CORRESPONDING", "MULTIPLY-CORRESPONDING", "DIVIDE-CORRESPONDING"
  ];
  const sourceStatementsByHead = new Map();
  for (const phrase of sourceStatementPhrases) {
    const tokens = phrase.split(" ");
    if (!sourceStatementsByHead.has(tokens[0])) sourceStatementsByHead.set(tokens[0], []);
    sourceStatementsByHead.get(tokens[0]).push({ phrase, tokens, object: phrase.replace(/[ -]/g, "_") });
  }

  function collectKnownInternalTables(statements, configs, fileName) {
    const names = new Set();
    const declarationStarts = new Set(["DATA", "TYPES", "STATICS", "CLASS-DATA", "FIELD-SYMBOLS"]);
    for (const statement of statements) {
      const start = getStatementStartKeyword(statement.raw);
      if (!declarationStarts.has(start)) continue;
      const objects = parseStatement(statement, configs, fileName, null, () => 0) || [];
      for (const object of objects) {
        const name = object && object.values && object.values.name && object.values.name.value;
        if (name && /\b(?:STANDARD|SORTED|HASHED)?\s*TABLE\b|\bTABLE\s+OF\b/i.test(object.raw || "")) names.add(String(name).toUpperCase());
      }
    }
    return names;
  }

  function parseProjectGrammarStatement(tokens, statement, configs, fileName, parentId, nextId, knownInternalTables) {
    const first = tokens[0] ? tokens[0].upper : "";
    const second = tokens[1] ? tokens[1].upper : "";
    let descriptor = first === "LOOP" && tokens.length === 1
      ? { phrase: "LOOP", object: "LOOP", endKeyword: "ENDLOOP" }
      : sourceStatementsByHead.get(first)?.find(entry => matchesTokens(tokens, 0, entry.tokens));
    if (descriptor && ["=", "?=", "+=", "-=", "*=", "/=", "&&="].includes(second)) return null;
    if (descriptor && (
      (first === "INSERT" && tokens.slice(2).some(t => t.upper === "INTO"))
      || (["MODIFY", "DELETE"].includes(first) && knownInternalTables.has(second)
        && ["INDEX", "USING", "FROM", "WHERE", "TRANSPORTING"].includes(tokens[2]?.upper))
    )) descriptor = null;
    const hasHostEscape = tokens.some((token) => String(token.raw || "").startsWith("@"));
    const tableAt = knownInternalTables.has(String(tokens[2] && tokens[2].raw || "").toUpperCase());
    if (!descriptor && first === "MODIFY" && second === "SCREEN") {
      descriptor = { phrase: "MODIFY SCREEN", object: "MODIFY_SCREEN" };
    } else if (!descriptor && first === "READ" && (second === "ENTITY" || second === "ENTITIES")) {
      descriptor = { phrase: `READ ${second}`, object: second === "ENTITY" ? "READ_ENTITY" : "READ_ENTITIES" };
    } else if (!descriptor && first === "MODIFY" && (second === "ENTITY" || second === "ENTITIES")) {
      descriptor = { phrase: `MODIFY ${second}`, object: second === "ENTITY" ? "MODIFY_ENTITY" : "MODIFY_ENTITIES" };
    } else if (!descriptor && first === "DELETE") {
      if (second === "FROM") {
        descriptor = tableAt ? { phrase: "DELETE", object: "DELETE_ITAB" }
          : hasHostEscape || tokens.some(t => t.upper === "UP" || t.upper === "ORDER") ? { phrase: "DELETE", object: "DELETE_SQL" }
            : { phrase: "DELETE", object: "DELETE_AMBIGUOUS" };
      } else if (hasHostEscape && tokens.some((token) => token.upper === "FROM")) {
        descriptor = { phrase: "DELETE", object: "DELETE_SQL" };
      } else if (second === "ADJACENT" || second === "TABLE" || second === "INDEX" || second === "WHERE" || knownInternalTables.has(String(tokens[1] && tokens[1].raw || "").toUpperCase())) {
        descriptor = { phrase: "DELETE", object: "DELETE_ITAB" };
      }
    } else if (!descriptor && first === "INSERT") {
      const raw = String(statement.raw || "");
      if (/\bINTO\s+TABLE\b/i.test(raw) || /^INSERT\s+(?:LINES\s+OF|INITIAL\s+LINE|VALUE\b)/i.test(raw)) {
        descriptor = { phrase: "INSERT", object: "INSERT_ITAB" };
      } else if (/\bFROM\b/i.test(raw) || /^INSERT\s+INTO\b/i.test(raw)) {
        descriptor = { phrase: "INSERT", object: "INSERT_SQL" };
      }
    } else if (!descriptor && first === "MODIFY") {
      if (second === "TABLE" || knownInternalTables.has(String(tokens[1] && tokens[1].raw || "").toUpperCase())
        || tokens.some((token) => ["INDEX", "TRANSPORTING", "USING", "WHERE"].includes(token.upper))) {
        descriptor = { phrase: "MODIFY", object: "MODIFY_ITAB" };
      } else if (hasHostEscape || hasModifySubquerySource(tokens)) {
        descriptor = { phrase: "MODIFY", object: "MODIFY_SQL" };
      } else if (tokens.some((token) => token.upper === "FROM")) {
        descriptor = { phrase: "MODIFY", object: "MODIFY_AMBIGUOUS" };
      }
    } else if (!descriptor && first === "UPDATE") {
      descriptor = { phrase: "UPDATE", object: "UPDATE_SQL" };
    }

    if (!descriptor) {
      descriptor = projectStatementGrammar.find((candidate) => matchesTokens(tokens, 0, candidate.phrase.split(/\s+/))) || null;
    }
    if (!descriptor && first === "RAISE") descriptor = { phrase: "RAISE", object: "RAISE" };
    if (!descriptor && first === "WITH" && second.startsWith("+")) descriptor = { phrase: "WITH", object: "WITH" };
    if (!descriptor && first === "GET" && /^[\w/]+$/.test(second)) descriptor = { phrase: "GET", object: "GET" };
    if (!descriptor) return null;
    if (descriptor.object === "INTERFACE" && tokens.some(t => t.upper === "DEFERRED")) {
      descriptor = { phrase: "INTERFACE", object: "INTERFACE_DEFERRED" };
    }
    const existing = configs.filter((config) => config.object === descriptor.object)
      .sort((left, right) => JSON.stringify(left).localeCompare(JSON.stringify(right)))[0];
    const config = existing || getGenericGrammarConfig(descriptor);
    const object = buildObjectFromRaw(statement.raw, config, statement, fileName, nextId(), parentId);
    if (object && descriptor.object === "WITH") {
      const definitions = extractTopLevelClauseRaw(statement.raw, ["WITH"], ["SELECT"]);
      const mainQuery = extractTopLevelClauseRaw(statement.raw, ["SELECT"], []);
      object.extras = { withQuery: { definitions, mainQuery } };
      if (isWithLoopQuery(mainQuery)) object.block = { endKeyword: "ENDWITH", endRaw: "", lineEnd: null };
    }
    return object;
  }

  function hasModifySubquerySource(tokens) {
    const fromIndex = tokens.findIndex((token) => token.upper === "FROM");
    return fromIndex >= 0
      && tokens[fromIndex + 1] && tokens[fromIndex + 1].raw === "("
      && tokens[fromIndex + 2] && tokens[fromIndex + 2].upper === "SELECT";
  }

  function getGenericGrammarConfig(descriptor) {
    if (genericGrammarConfigs.has(descriptor.object)) return genericGrammarConfigs.get(descriptor.object);
    const captureName = descriptor.object === "ASSERT" || descriptor.object === "CHECK" || descriptor.object === "WHILE"
      ? "condition" : "raw";
    const config = normalizeConfig({
      object: descriptor.object,
      match: { startPhrase: descriptor.phrase },
      ...(descriptor.endKeyword ? { block: { endKeyword: descriptor.endKeyword } } : {}),
      ...(captureName === "condition" ? { extras: { type: "ifCondition" } } : {}),
      statementHeadOnly: true,
      keywordPhrases: { [descriptor.phrase]: "stmt" },
      captureRules: [{ after: descriptor.phrase, name: captureName, label: captureName, capture: "source" }]
    });
    genericGrammarConfigs.set(descriptor.object, config);
    return config;
  }

  function parseStatements(statements, configs, fileName, knownInternalTables = new Set(), knownMacros = new Set()) {
    const roots = [];
    const stack = [];
    let nextId = 1;

    for (const statement of statements) {
      const statementStart = getStatementStartKeyword(statement.raw);
      let currentFrame = stack.length ? stack[stack.length - 1] : null;
      const startsElseSibling = Boolean(
        ["ELSE", "ELSEIF"].includes(statementStart)
        && currentFrame
        && currentFrame.endKeyword === "ENDIF"
        && currentFrame.node
        && ["IF", "ELSEIF"].includes(currentFrame.node.objectType)
      );

      if (startsElseSibling) {
        currentFrame.node.block.lineEnd = Math.max(
          Number(currentFrame.node.lineStart || 0) || 0,
          (Number(statement.lineStart || 0) || 0) - 1
        );
        stack.pop();
        currentFrame = stack.length ? stack[stack.length - 1] : null;
      }

      if (currentFrame && statementStart === currentFrame.endKeyword) {
        currentFrame.node.block.endRaw = statement.raw;
        currentFrame.node.block.lineEnd = statement.lineStart;
        stack.pop();
        continue;
      }

      const parentId = currentFrame ? currentFrame.node.id : null;
      const parsedList = parseStatement(statement, configs, fileName, parentId, () => nextId++, knownInternalTables, knownMacros);
      if (!parsedList || !parsedList.length) {
        continue;
      }

      const targetList = currentFrame ? currentFrame.node.children : roots;
      const statementSegmentIndex = Number.isFinite(Number(statement.segmentIndex))
        ? Math.max(0, Math.floor(Number(statement.segmentIndex)))
        : null;
      for (const node of parsedList) {
        if (statementSegmentIndex !== null && node && typeof node === "object" && node.segmentIndex === undefined) {
          node.segmentIndex = statementSegmentIndex;
        }
        if (startsElseSibling && ["ELSE", "ELSEIF"].includes(node.objectType) && !node.block) {
          node.block = {
            endKeyword: "ENDIF",
            endRaw: "",
            lineEnd: null
          };
        }
        targetList.push(node);
        if (node.block && node.block.endKeyword
          && !(node.objectType === "CLASS" && /\bDEFERRED\b/i.test(statement.raw || ""))) {
          stack.push({ node, endKeyword: node.block.endKeyword });
        }
      }
    }

    return roots;
  }

  function getStatementStartKeyword(raw) {
    const tokens = tokenize(raw);
    if (!tokens.length) {
      return "";
    }
    return tokens[0].upper;
  }

  function parseStatement(statement, configs, fileName, parentId, nextId, knownInternalTables = new Set(), knownMacros = new Set()) {
    const tokens = tokenize(statement.raw);
    if (tokens.length === 0) {
      return null;
    }
    if (["=", "+=", "-=", "*=", "/=", "&&=", "?="].includes(tokens[1]?.raw)
      && !isMethodCallExpressionStatement(statement.raw)) {
      const assignment = configs.find(config => config.match?.type === "assignment");
      if (assignment) return [buildObjectFromRaw(statement.raw, assignment, statement, fileName, nextId(), parentId)];
    }

    if (/^EXEC\s+SQL(?:\s|\.)/i.test(String(statement.raw || "").trim())) {
      const normalizedNativeSqlRaw = String(statement.raw || "")
        .replace(/^(\s*EXEC\s+SQL)\s*\./i, "$1")
        .replace(/\bENDEXEC\s*\.\s*$/i, "ENDEXEC");
      const object = buildObjectFromRaw(
        normalizedNativeSqlRaw,
        nativeSqlStatementConfig,
        { ...statement, raw: normalizedNativeSqlRaw },
        fileName,
        nextId(),
        parentId
      );
      if (object) object.raw = statement.raw;
      return object ? [object] : null;
    }

    if (/^CALL\s+(?!FUNCTION\b|METHOD\b|TRANSACTION\b|SCREEN\b|DIALOG\b|CUSTOMER-FUNCTION\b|BADI\b|TRANSFORMATION\b|DATABASE\s+PROCEDURE\b|SELECTION-SCREEN\b)(?:'[^']*'|`[^`]*`|[A-Za-z_][A-Za-z0-9_~-]*)(?=\s|\.|$)/i.test(String(statement.raw || "").trim())) {
      const object = buildObjectFromRaw(statement.raw, cFunctionCallConfig, statement, fileName, nextId(), parentId);
      return object ? [object] : null;
    }

    if (tokens[0].upper === "DEFINE") {
      const object = buildObjectFromRaw(statement.raw, macroDefinitionConfig, statement, fileName, nextId(), parentId);
      return object ? [object] : null;
    }

    if (knownMacros.has(tokens[0].upper)) {
      const config = buildMacroCallConfig(tokens[0].raw);
      const object = buildObjectFromRaw(statement.raw, config, statement, fileName, nextId(), parentId);
      if (object) {
        object.values = {
          name: {
            name: "name",
            value: tokens[0].raw,
            label: "macro-name",
            userDesc: "",
            codeDesc: ""
          },
          ...object.values
        };
      }
      return object ? [object] : null;
    }

    if (tokens[0].upper === "WHILE") {
      const object = buildObjectFromRaw(statement.raw, whileStatementConfig, statement, fileName, nextId(), parentId);
      return object ? [object] : null;
    }

    if (isStaticMethodCallStatement(statement.raw)) {
      const methodConfig = configs.filter((config) => String(config.match && config.match.type || "").toLowerCase() === "methodcallexpr")
        .sort((left, right) => JSON.stringify(left).localeCompare(JSON.stringify(right)))[0];
      const object = methodConfig
        ? buildObjectFromRaw(statement.raw, methodConfig, statement, fileName, nextId(), parentId)
        : null;
      if (object) return [object];
    }

    if (isMethodCallExpressionStatement(statement.raw)) {
      const methodConfig = configs.filter((config) => String(config.match && config.match.type || "").toLowerCase() === "methodcallexpr")
        .sort((left, right) => JSON.stringify(left).localeCompare(JSON.stringify(right)))[0];
      const object = methodConfig
        ? buildObjectFromRaw(statement.raw, methodConfig, statement, fileName, nextId(), parentId)
        : null;
      if (object) return [object];
    }

    const hasConcatenateConfig = tokens[0].upper === "CONCATENATE"
      && configs.some((config) => config.object === "CONCATENATE");
    const hasConfiguredTablesDeclaration = tokens[0].upper === "TABLES"
      && configs.some((config) => config.object === "TABLES");
    const grammarObject = hasConcatenateConfig || hasConfiguredTablesDeclaration ? null
      : parseProjectGrammarStatement(tokens, statement, configs, fileName, parentId, nextId, knownInternalTables);
    if (grammarObject) return [grammarObject];

    for (const config of getOrderedMatchingConfigs(tokens, configs, statement.raw)) {

      if (statement.declarationChain) {
        const chainedObjects = [];
        const structStack = [];
        const chainPrefix = config.match?.startKeyword || "";
        for (const segment of statement.declarationChain) {
          const raw = segment.raw;
          const obj = buildObjectFromRaw(raw, config, segment, fileName, nextId(), parentId);
          if (!obj) {
            continue;
          }

          const segTokens = tokenize(raw);
          const marker = detectStructMarkerFromTokens(segTokens, chainPrefix);
          if (marker) {
            const normalizedName = normalizeIdentifierCandidate(marker.name);
            const nameUpper = normalizedName ? normalizedName.toUpperCase() : "";
            const rootUpper = structStack.length ? structStack[0].nameUpper : nameUpper;
            const isRootBegin = marker.kind === "BEGIN" && structStack.length === 0;

            if (marker.kind === "BEGIN") {
              structStack.push({ nameUpper, name: normalizedName || marker.name });
            } else if (marker.kind === "END") {
              // Pop 1 level when names match; otherwise just pop once (best-effort).
              if (structStack.length) {
                const top = structStack[structStack.length - 1];
                if (top && top.nameUpper && top.nameUpper === nameUpper) {
                  structStack.pop();
                } else {
                  structStack.pop();
                }
              }
            }

            attachStructMeta(obj, {
              kind: marker.kind,
              rootNameUpper: rootUpper || nameUpper,
              depth: marker.kind === "BEGIN" ? structStack.length : structStack.length + 1,
              isDecl: isRootBegin
            });
          } else if (structStack.length) {
            attachStructMeta(obj, {
              kind: "FIELD",
              rootNameUpper: structStack[0].nameUpper,
              depth: structStack.length,
              isDecl: false
            });
          } else {
            attachStructMeta(obj, null);
          }

          chainedObjects.push(obj);
        }

        return chainedObjects.length ? chainedObjects : null;
      }

      const object = buildObjectFromRaw(statement.raw, config, statement, fileName, nextId(), parentId);
      const startKeyword = config.match && config.match.startKeyword;
      if (object && startKeyword) {
        const marker = detectStructMarkerFromTokens(tokenize(statement.raw), startKeyword);
        if (marker) {
          const normalizedName = normalizeIdentifierCandidate(marker.name);
          const nameUpper = normalizedName ? normalizedName.toUpperCase() : "";
          attachStructMeta(object, {
            kind: marker.kind,
            rootNameUpper: nameUpper,
            depth: 1,
            isDecl: marker.kind === "BEGIN"
          });
        } else {
          attachStructMeta(object, null);
        }
      }
      return object ? [object] : null;
    }

    return null;
  }

  function isStaticMethodCallStatement(raw) {
    const text = String(raw || "").trim().replace(/\.\s*$/, "");
    return ABAP_STATIC_METHOD_CALL_PATTERN.test(text);
  }

  function getOrderedMatchingConfigs(tokens, configs, raw) {
    return configs.filter((config) => matchesConfig(tokens, config, raw)).sort((left, right) => {
      const leftMatch = left.match || {};
      const rightMatch = right.match || {};
      const leftPriority = leftMatch.type ? 2 : 0;
      const rightPriority = rightMatch.type ? 2 : 0;
      if (leftPriority !== rightPriority) return rightPriority - leftPriority;
      const leftPhraseLength = (leftMatch.startTokens || []).length;
      const rightPhraseLength = (rightMatch.startTokens || []).length;
      if (leftPhraseLength !== rightPhraseLength) return rightPhraseLength - leftPhraseLength;
      const leftKey = `${leftMatch.startKeyword || ""}|${left.object || ""}|${JSON.stringify(left)}`;
      const rightKey = `${rightMatch.startKeyword || ""}|${right.object || ""}|${JSON.stringify(right)}`;
      return leftKey.localeCompare(rightKey);
    });
  }

  function detectStructMarkerFromTokens(tokens, startKeyword) {
    if (!startKeyword || !Array.isArray(tokens) || tokens.length < 4) {
      return null;
    }

    if (!tokens[0] || tokens[0].upper !== String(startKeyword).toUpperCase()) {
      return null;
    }

    const t1 = tokens[1] ? tokens[1].upper : "";
    const t2 = tokens[2] ? tokens[2].upper : "";
    const t3 = tokens[3] ? tokens[3].raw : "";

    if (t1 === "BEGIN" && t2 === "OF" && t3) {
      return { kind: "BEGIN", name: t3 };
    }

    if (t1 === "END" && t2 === "OF" && t3) {
      return { kind: "END", name: t3 };
    }

    return null;
  }

  function attachStructMeta(obj, meta) {
    if (!obj) {
      return;
    }

    if (!meta) {
      return;
    }

    const existingExtras = obj.extras && typeof obj.extras === "object" ? obj.extras : null;
    obj.extras = {
      ...(existingExtras || {}),
      structDef: {
        kind: meta.kind || "",
        rootNameUpper: meta.rootNameUpper || "",
        depth: Number(meta.depth || 0) || 0,
        isDecl: Boolean(meta.isDecl)
      }
    };
  }

  function matchesConfig(tokens, config, raw) {
    const match = config.match || {};
    const matchType = match.type ? String(match.type).trim().toLowerCase() : "";
    if (matchType === "assignment") {
      return isAssignmentStatement(tokens, raw) && !isMethodCallExpressionStatement(raw);
    }
    if (matchType === "methodcallexpr") {
      return isMethodCallExpressionStatement(raw);
    }
    if (match.startTokens && match.startTokens.length) {
      return matchesTokens(tokens, 0, match.startTokens);
    }

    const startKeyword = match.startKeyword;
    if (startKeyword) {
      return tokens[0].upper === startKeyword;
    }

    return false;
  }

  function buildObjectFromRaw(raw, config, statement, fileName, id, parentId) {
    const tokens = tokenize(raw);
    if (tokens.length === 0) {
      return null;
    }

    const commentText = statement.comment;
    const commentLines = config.object === "FUNCTION" && Array.isArray(statement.functionInterfaceCommentLines)
      ? statement.functionInterfaceCommentLines : statement.commentLines || [];
    const lineStart = statement.lineStart;

    const clauseTokens = config.object === "UPDATE_SQL" && raw.includes("(")
      ? tokenizeSqlClauses(raw) : tokens;
    const keywordEntries = detectKeywords(clauseTokens, config);
    const match = config.match || {};
    const matchType = match.type ? String(match.type).trim().toLowerCase() : "";
    let valueEntries = [];
    if (matchType === "assignment") {
      valueEntries = captureAssignmentValues(tokens, raw);
    } else if (matchType === "methodcallexpr") {
      valueEntries = captureMethodCallExpressionValues(raw);
    } else {
      valueEntries = captureValues(clauseTokens, config, commentText, raw);
    }
    const performIfFound = config.object === "PERFORM" && hasKeywordSequence(raw, ["IF", "FOUND"]);
    if (performIfFound) {
      valueEntries = valueEntries.filter((entry) => entry.name !== "ifCondition");
    }
    if (config.object === "DO" && hasKeywordSequence(raw, ["DO", "VARYING"])) {
      valueEntries = valueEntries.filter((entry) => entry.name !== "times");
    }
    if (/_SQL$/.test(String(config.object || ""))) {
      const capturedNames = new Set();
      valueEntries = valueEntries.filter((entry) => {
        if (capturedNames.has(entry.name)) return false;
        capturedNames.add(entry.name);
        return true;
      });
    }

    const keywords = groupEntriesByKey(keywordEntries, "label");
    const values = groupEntriesByKey(valueEntries, "name");

    const extras = buildExtras(config, {
      raw,
      values,
      commentLines,
      config
    });
    const objectExtras = statement.statementChain
      ? { ...extras, statementChain: statement.statementChain }
      : extras;
    augmentCustomStatementKeywords(keywords, config.object, extras, tokens);
    const block = config.block && config.block.endKeyword
      ? {
          endKeyword: config.block.endKeyword,
          endRaw: "",
          lineEnd: null
        }
      : null;

    return new AbapObject({
      id,
      parent: parentId,
      objectType: config.object,
      file: fileName,
      lineStart,
      raw,
      block,
      extras: objectExtras,
      comment: commentText,
      keywords,
      values,
      children: []
    });
  }

  function isAssignmentStatement(tokens, raw) {
    if (!Array.isArray(tokens)) {
      return false;
    }

    const assignmentOps = new Set(["=", "+=", "-=", "*=", "/=", "&&=", "?="]);
    if (tokens.length >= 3 && assignmentOps.has(tokens[1] && tokens[1].upper)) {
      return true;
    }
    const lexicalTokens = getAssignmentLexicalTokens(raw);
    return lexicalTokens.length >= 3 && (assignmentOps.has(lexicalTokens[1].raw)
      || Boolean(findTableAssignmentOperator(lexicalTokens)));
  }

  function findTableAssignmentOperator(tokens) {
    if (tokens[0]?.kind !== "identifier" || tokens[1]?.raw !== "[") return null;
    let depth = 0;
    for (const token of tokens.slice(1)) {
      if (token.raw === "[") depth++;
      if (token.raw === "]") depth--;
      if (depth === 0 && ["=", "+=", "-=", "*=", "/=", "&&=", "?="].includes(token.raw)) return token;
    }
    return null;
  }

  function getAssignmentLexicalTokens(raw) {
    return lexAbapSource(String(raw || "")).tokens
      .filter((token) => token.kind !== "period" && token.kind !== "comment");
  }

  function hasKeywordSequence(raw, expected) {
    const words = tokenize(raw).map((token) => token.upper);
    return words.some((word, index) => expected.every((expectedWord, offset) => words[index + offset] === expectedWord));
  }

  function isMethodCallExpressionStatement(raw) {
    if (/^(?:IF|ELSEIF|CHECK|ASSERT|WHILE|UNTIL|COND|SWITCH)\b/i.test(String(raw || "").trim())) {
      return false;
    }
    return Boolean(parseMethodCallExpressionFromRaw(raw));
  }

  function buildExtras(config, context) {
    if (config.object === "WHEN") {
      return buildWhenExtras(context);
    }
    const extrasConfig = config.extras || null;
    if (!extrasConfig || !extrasConfig.type) {
      return null;
    }

    if (extrasConfig.type === "form") {
      return buildFormExtras(context);
    }

    if (extrasConfig.type === "function") {
      return buildFunctionExtras(context);
    }

    if (extrasConfig.type === "callFunction") {
      return buildCallFunctionExtras(context);
    }

    if (extrasConfig.type === "callMethod") {
      return buildCallMethodExtras(context);
    }

    if (extrasConfig.type === "callMethodExpr") {
      return buildCallMethodExprExtras(context);
    }

    if (extrasConfig.type === "methodSignature") {
      return buildMethodSignatureExtras(context);
    }

    if (extrasConfig.type === "performCall") {
      return buildPerformCallExtras(context);
    }

    if (extrasConfig.type === "submit") {
      return buildSubmitExtras(context);
    }

    if (extrasConfig.type === "ifCondition") {
      return buildIfConditionExtras(context);
    }

    if (extrasConfig.type === "selectStatement") {
      return buildSelectExtras(context);
    }

    if (extrasConfig.type === "readTable") {
      return buildReadTableExtras(context);
    }

    if (extrasConfig.type === "loopAtItab") {
      return buildLoopAtItabExtras(context);
    }

    if (extrasConfig.type === "modifyItab") {
      return buildModifyItabExtras(context);
    }

    if (extrasConfig.type === "deleteItab") {
      return buildDeleteItabExtras(context);
    }

    if (extrasConfig.type === "append") {
      return buildAppendExtras(context);
    }

    if (extrasConfig.type === "emlRead" || extrasConfig.type === "emlModify") {
      return buildEmlExtras(context, extrasConfig.type === "emlRead");
    }

    if (extrasConfig.type === "concatenate") {
      return buildConcatenateExtras(context);
    }

    if (extrasConfig.type === "stringProcessing") {
      return buildStringProcessingExtras({ ...context, statement: extrasConfig.statement });
    }

    if (extrasConfig.type === "message") {
      return buildMessageExtras(context);
    }

    if (extrasConfig.type === "write") {
      return buildWriteExtras(context);
    }

    return null;
  }

  function buildFormExtras({ raw, values, commentLines }) {
    const map = valuesToFirstValueMap(values);
    const formName = map.name || "";

    const commentInfo = parseFormDocComment(commentLines || []);
    const signature = parseFormSignature(map);

    const docsByNameUpper = new Map(
      commentInfo.params.map((param) => [param.name.toUpperCase(), param])
    );

    const params = signature.params.map((param) => {
      const doc = docsByNameUpper.get(param.name.toUpperCase());
      return {
        ...param,
        doc: doc ? { direction: doc.direction, text: doc.text } : null
      };
    });

    const docOnly = commentInfo.params
      .filter((param) => !signature.namesUpper.has(param.name.toUpperCase()))
      .map((param) => ({
        name: param.name,
        section: "DOC_ONLY",
        typing: null,
        doc: { direction: param.direction, text: param.text }
      }));

    return {
      form: {
        name: formName,
        nameFromComment: commentInfo.formName || "",
        params: [...params, ...docOnly],
        exceptions: signature.exceptions
      }
    };
  }

  function buildFunctionExtras({ raw, values, commentLines }) {
    const map = valuesToFirstValueMap(values);
    const interfaceInfo = parseFunctionInterfaceComment(commentLines || []);
    return {
      function: {
        name: map.name || "",
        params: interfaceInfo.params,
        exceptions: interfaceInfo.exceptions,
        hasLocalInterface: interfaceInfo.hasLocalInterface
      }
    };
  }

  function buildCallFunctionExtras({ raw, values }) {
    const map = valuesToFirstValueMap(values);
    const callFunction = {
      name: map.name || "",
      destination: map.destination || "",
      exporting: parseAssignments(map.exportingRaw || ""),
      importing: parseAssignments(map.importingRaw || ""),
      changing: parseAssignments(map.changingRaw || ""),
      tables: parseAssignments(map.tablesRaw || ""),
      exceptions: parseAssignments(map.exceptionsRaw || "")
    };
    const rawText = raw || "";
    const optionalValues = [
      ["task", map.task],
      ["callbackMethod", map.callbackMethod],
      ["callbackForm", map.callbackForm]
    ];
    for (const [name, value] of optionalValues) {
      if (value) callFunction[name] = value;
    }
    const optionalFlags = [
      ["inUpdateTask", /\bIN\s+UPDATE\s+TASK\b/i.test(rawText)],
      ["inBackgroundTask", /\bIN\s+BACKGROUND\s+TASK\b/i.test(rawText)],
      ["startingNewTask", /\bSTARTING\s+NEW\s+TASK\b/i.test(rawText)],
      ["asSeparateUnit", /\bAS\s+SEPARATE\s+UNIT\b/i.test(rawText)]
    ];
    for (const [name, enabled] of optionalFlags) {
      if (enabled) callFunction[name] = true;
    }
    return { callFunction };
  }

  function buildCallMethodExtras({ raw, values }) {
    const map = valuesToFirstValueMap(values);
    const targetEntry = getFirstValueEntry(values, "target");
    let target = map.target || "";
    let receivingRaw = String(map.receivingRaw || "").replace(/\s*\)+\s*$/, "").trim();
    if (receivingRaw && !/=/.test(receivingRaw)) receivingRaw = `result = ${receivingRaw}`;
    const rawText = String(raw || "");
    const methodTargetMatch = ABAP_METHOD_CALL_TARGET_PATTERN.exec(rawText.replace(/^CALL\s+METHOD\s+/i, "").trim());
    const targetMatch = rawText.match(/^CALL\s+METHOD\s+(.+?)(?:\s*=\s*(?!>)([^\s.]+))?(?:\s+EXPORTING|\s+IMPORTING|\s+CHANGING|\s+RECEIVING|\s+EXCEPTIONS|\s+PARAMETER-TABLE|\s+EXCEPTION-TABLE|\s+NO\s+FLUSH|\s*\.)/i);
    if (methodTargetMatch) {
      target = methodTargetMatch[1].trim();
    } else if (targetMatch) {
      target = targetMatch[1].trim();
      if (!receivingRaw && targetMatch[2]) receivingRaw = `result = ${targetMatch[2].trim()}`;
    }
    if (targetEntry && target) targetEntry.value = target;

    const callMethod = {
      target,
      exporting: parseAssignments(map.exportingRaw || ""),
      importing: parseAssignments(map.importingRaw || ""),
      changing: parseAssignments(map.changingRaw || ""),
      receiving: parseAssignments(receivingRaw),
      exceptions: parseAssignments(map.exceptionsRaw || ""),
      parameterTable: map.parameterTable || "",
      exceptionTable: map.exceptionTable || ""
    };
    if (/\bNO\s+FLUSH\b/i.test(rawText)) {
      callMethod.noFlush = true;
    }
    return { callMethod };
  }

  function buildCallMethodExprExtras({ raw, values }) {
    const map = valuesToFirstValueMap(values);
    const parsed = parseMethodCallExpressionFromRaw(raw);
    const sections = parsed ? parsed.sectionRawByName : {
      exportingRaw: "",
      importingRaw: "",
      changingRaw: "",
      receivingRaw: "",
      exceptionsRaw: ""
    };

    const receivingRaw = map.receivingRaw
      || sections.receivingRaw
      || (parsed && parsed.receivingTarget ? `result = ${parsed.receivingTarget}` : "");
    const hasNamedSections = /\b(?:EXPORTING|IMPORTING|CHANGING|RECEIVING|EXCEPTIONS)\b/i.test(parsed ? parsed.argsRaw : "");
    const hasNamedArguments = Boolean(
      parsed
      && parseAssignments(sections.exportingRaw || "").length
    );

    return {
      callMethod: {
        target: map.target || (parsed ? parsed.callTarget : ""),
        exporting: parseAssignments(map.exportingRaw || sections.exportingRaw || ""),
        importing: parseAssignments(map.importingRaw || sections.importingRaw || ""),
        changing: parseAssignments(map.changingRaw || sections.changingRaw || ""),
        receiving: parseAssignments(receivingRaw),
        exceptions: parseAssignments(map.exceptionsRaw || sections.exceptionsRaw || ""),
        positional: !hasNamedSections && !hasNamedArguments && parsed && parsed.argsRaw
          ? [{ value: parsed.argsRaw }]
          : []
      }
    };
  }

  function buildMethodSignatureExtras({ values }) {
    const map = valuesToFirstValueMap(values);
    const signature = parseMethodSignature(map);

    return {
      methodSignature: signature
    };
  }

  function parseMethodSignature(valueMap) {
    const importingParams = parseFormParamDefs("IMPORTING", valueMap.importingRaw || "");

    const exportingParams = parseFormParamDefs("EXPORTING", valueMap.exportingRaw || "");
    const changingParams = parseFormParamDefs("CHANGING", valueMap.changingRaw || "");
    const returningParams = parseFormParamDefs("RETURNING", valueMap.returningRaw || "");
    const exceptions = parseFormExceptions(valueMap.raisingRaw || "");

    return {
      name: valueMap.name || "",
      params: [...importingParams, ...exportingParams, ...changingParams, ...returningParams],
      exceptions
    };
  }

  function getValueEntryList(values, name) {
    if (!values || typeof values !== "object") {
      return [];
    }
    const entryOrList = values[name];
    if (Array.isArray(entryOrList)) {
      return entryOrList.filter((entry) => entry && typeof entry === "object");
    }
    return entryOrList && typeof entryOrList === "object" ? [entryOrList] : [];
  }

  function getFirstValueEntry(values, name) {
    const entries = getValueEntryList(values, name);
    return entries.length ? entries[0] : null;
  }

  function buildAppendExtras({ values }) {
    const what = getFirstValueEntry(values, "what");
    const linesSource = getFirstValueEntry(values, "source");
    const toEntries = getValueEntryList(values, "to");
    const isLinesOf = Boolean(linesSource);
    const isInitialLine = !isLinesOf && String(what && what.value || "").trim().toUpperCase() === "INITIAL";
    const target = toEntries.length ? toEntries[toEntries.length - 1] : null;

    return {
      append: {
        variant: isLinesOf ? "linesOf" : (isInitialLine ? "initialLine" : "single"),
        source: isLinesOf ? linesSource : (isInitialLine ? null : what),
        target,
        range: {
          from: getFirstValueEntry(values, "from"),
          to: isLinesOf && toEntries.length > 1 ? toEntries[toEntries.length - 2] : null,
          step: getFirstValueEntry(values, "step"),
          usingKey: getFirstValueEntry(values, "usingKey")
        },
        sortedBy: valuesToFirstValueMap(values).sortedBy || "",
        result: {
          assigning: getFirstValueEntry(values, "assigning"),
          refInto: getFirstValueEntry(values, "refInto")
        }
      }
    };
  }

  function buildEmlExtras({ raw, values }, isRead) {
    const options = isRead ? ["FIELDS", "WITH", "FROM", "RESULT"] : ["CREATE", "UPDATE", "DELETE", "MAPPED"];
    const clauses = extractEmlClauses(raw, [...options, "FAILED", "REPORTED"]);
    const header = clauses[0];
    if (!header) return {};
    const mode = clauses.find(clause => clause.keyword === "IN LOCAL MODE");
    const businessObject = header.value || mode?.value || "";
    const entities = clauses.filter(clause => clause.keyword === "ENTITY").map(clause => clause.value);
    const entity = entities[0] || businessObject;
    const detail = { businessObject, entity, entities, mode: mode ? "LOCAL" : "", clauses };
    const entries = [];
    function addValue(name, value, label) {
      const entry = makeCustomValueEntry(name, value, label);
      if (entry) entries.push(entry);
    }
    addValue("businessObject", businessObject, "business-object");
    if (!header.value && mode?.value) addValue("localBusinessObject", mode.value, "business-object");
    for (const name of entities.length ? entities : [entity]) addValue("entity", name, "entity");
    for (const keyword of [...options, "FAILED", "REPORTED"]) {
      const name = keyword.toLowerCase();
      const matches = clauses.filter(clause => clause.keyword === keyword || (keyword === "FIELDS" && clause.keyword === "ALL FIELDS"));
      detail[name] = (name === "fields" ? matches[0]?.raw : matches[0]?.value) || "";
      for (const clause of matches) addValue(name + "Raw", clause.value, name);
    }
    replaceCustomCapturedValues(values, entries);
    return isRead ? { readEntity: detail } : { modifyEntity: detail };
  }

  function extractEmlClauses(raw, keywords) {
    const source = String(raw || "");
    const tokens = lexAbapSource(source).tokens.filter((token) => token.kind !== "comment");
    if (tokens.length < 2) return [];

    const first = tokens[0].upper;
    const second = tokens[1].upper;
    if (!((first === "READ" || first === "MODIFY") && (second === "ENTITY" || second === "ENTITIES"))) {
      return [];
    }

    const depthByIndex = [];
    let depth = 0;
    for (let index = 0; index < tokens.length; index += 1) {
      depthByIndex[index] = depth;
      if (tokens[index].raw === "(" || tokens[index].raw === "{" || tokens[index].raw === "[") depth += 1;
      if (tokens[index].raw === ")" || tokens[index].raw === "}" || tokens[index].raw === "]") depth = Math.max(0, depth - 1);
    }

    const headerLength = tokens[2] && tokens[2].upper === "OF" ? 3 : 2;
    const markers = [{ keyword: tokens.slice(0, headerLength).map((token) => token.upper).join(" "), index: 0, length: headerLength }];
    const candidates = ["IN LOCAL MODE", "ENTITY", "ALL FIELDS", ...(keywords || [])]
      .map((keyword) => String(keyword).trim().toUpperCase())
      .filter(Boolean)
      .sort((left, right) => right.split(/\s+/).length - left.split(/\s+/).length);
    for (let index = headerLength; index < tokens.length; index += 1) {
      if (depthByIndex[index] !== 0) continue;
      const keyword = candidates.find((candidate) => {
        const words = candidate.split(/\s+/);
        return words.every((word, offset) => {
          const token = tokens[index + offset];
          return token && depthByIndex[index + offset] === 0 && token.upper === word;
        });
      });
      if (!keyword) continue;
      const length = keyword.split(/\s+/).length;
      markers.push({ keyword, index, length });
      index += length - 1;
    }

    const period = tokens.find((token, index) => index > 0 && token.kind === "period" && depthByIndex[index] === 0);
    const sourceEnd = period ? period.offsetStart : source.length;
    return markers.map((marker, markerIndex) => {
      const next = markers[markerIndex + 1];
      const start = tokens[marker.index].offsetStart;
      const markerEnd = tokens[marker.index + marker.length - 1].offsetEnd;
      const end = next ? Math.min(tokens[next.index].offsetStart, sourceEnd) : sourceEnd;
      const clauseRaw = source.slice(start, end).trim();
      return {
        keyword: marker.keyword,
        value: source.slice(markerEnd, end).trim(),
        raw: clauseRaw
      };
    });
  }

  function buildConcatenateExtras({ raw, values }) {
    const map = valuesToFirstValueMap(values);
    const linesOf = String(map.linesOf || "").trim();
    const sourcesRaw = linesOf ? "" : String(map.sourcesRaw || "").trim();
    const upperRaw = String(raw || "").toUpperCase();

    return {
      concatenate: {
        variant: linesOf ? "linesOf" : "sources",
        sources: linesOf ? [] : parseArgumentTokens(sourcesRaw).map((value) => ({ value })),
        sourcesRaw,
        linesOf,
        target: map.target || "",
        separator: map.separator || "",
        inCharacterMode: /\bIN\s+CHARACTER\s+MODE\b/.test(upperRaw),
        inByteMode: /\bIN\s+BYTE\s+MODE\b/.test(upperRaw),
        respectingBlanks: /\bRESPECTING\s+BLANKS\b/.test(upperRaw)
      }
    };
  }

  function buildStringProcessingExtras({ raw, values, statement }) {
    const kind = String(statement || "").trim().toUpperCase();
    const tokens = tokenize(raw);
    const valueEntries = [];
    const add = (name, value, keywordLabel, keywordText) => {
      const text = String(value || "").trim();
      if (!text) return null;
      const entry = makeCustomValueEntry(name, text, keywordLabel);
      entry.keywordText = keywordText || keywordLabel;
      valueEntries.push(entry);
      return entry;
    };
    const textAfter = (start, stopWords) => {
      const end = findStringClauseIndex(tokens, start, stopWords);
      return { value: tokens.slice(start, end).map(token => token.raw).join(" ").trim(), end };
    };
    const clauseValue = (start, stopWords) => textAfter(start, stopWords);

    if (kind === "CONDENSE") {
      add("text", textAfter(1, ["NO-GAPS"]).value, "text", "Text");
      if (tokens.some(token => token.upper === "NO-GAPS")) add("noGaps", "NO-GAPS", "no-gaps", "NO-GAPS");
    } else if (kind === "SHIFT") {
      add("text", textAfter(1, ["BY", "UP", "LEFT", "RIGHT", "CIRCULAR", "DELETING", "IN"]).value, "text", "Text");
      const upTo = findStringTopLevelTokenIndex(tokens, 2, (token, index) => token.upper === "UP"
        && tokens[index + 1]?.upper === "TO");
      const deleting = findStringTopLevelTokenIndex(tokens, 2, (token) => token.upper === "DELETING");
      const by = findStringTopLevelTokenIndex(tokens, 2, (token) => token.upper === "BY");
      const directionTokens = [];
      let directionDepth = 0;
      for (let index = 2; index < tokens.length; index += 1) {
        const token = tokens[index];
        if (directionDepth === 0 && ["LEFT", "RIGHT", "CIRCULAR"].includes(token.upper)) {
          directionTokens.push(token.raw);
        }
        if (["(", "{", "["].includes(token.raw)) directionDepth += 1;
        if ([")", "}", "]"].includes(token.raw)) directionDepth = Math.max(0, directionDepth - 1);
      }
      let upToValue = "";
      let deletingValue = "";
      let placesValue = "";
      if (upTo >= 0) {
        upToValue = textAfter(upTo + 2, ["LEFT", "RIGHT", "CIRCULAR", "IN"]).value;
      } else if (deleting >= 0) {
        const edge = tokens[deleting + 1];
        if (edge && ["LEADING", "TRAILING"].includes(edge.upper)) {
          const target = textAfter(deleting + 2, ["IN"]);
          deletingValue = ` ${edge.raw} ${target.value}`.trim();
        } else {
          deletingValue = textAfter(deleting + 1, ["IN"]).value;
        }
      } else if (by >= 0) {
        placesValue = textAfter(by + 1, ["PLACES", "LEFT", "RIGHT", "CIRCULAR", "IN"]).value;
      }
      if (directionTokens.length) {
        add("direction", directionTokens.join(" "), "direction", "Direction");
      }
      if (upToValue) add("upTo", upToValue, "up-to", "UP TO");
      if (deletingValue) add("deleting", deletingValue, "deleting", "DELETING");
      if (placesValue) add("places", placesValue, "places", "BY");
      const mode = findStringTopLevelTokenIndex(tokens, 2, (token, index) => token.upper === "IN"
        && ["BYTE", "CHARACTER"].includes(tokens[index + 1]?.upper)
        && tokens[index + 2]?.upper === "MODE");
      if (mode >= 0) add("mode", `${tokens[mode + 1].raw} ${tokens[mode + 2].raw}`, "mode", "MODE");
    } else if (kind === "TRANSLATE") {
      add("text", textAfter(1, ["TO", "USING"]).value, "text", "Text");
      const to = findStringTopLevelTokenIndex(tokens, 2, (token) => token.upper === "TO");
      const using = findStringTopLevelTokenIndex(tokens, 2, (token) => token.upper === "USING");
      if (to >= 0) {
        add("case", textAfter(to + 1, []).value, "case", "TO");
      } else if (using >= 0) {
        add("mask", textAfter(using + 1, []).value, "mask", "USING");
      }
    } else if (kind === "SPLIT") {
      const at = findStringTopLevelTokenIndex(tokens, 2, (token) => token.upper === "AT");
      const into = findStringTopLevelTokenIndex(tokens, 2, (token) => token.upper === "INTO");
      add("source", textAfter(1, ["AT"]).value, "source", "Source");
      if (at >= 0) add("separator", textAfter(at + 1, ["INTO"]).value, "separator", "AT");
      if (into >= 0) {
        const start = into + 1;
        if (tokens[start] && tokens[start].upper === "TABLE") {
          add("targetTable", tokens[start + 1] && tokens[start + 1].raw, "target-table", "INTO TABLE");
        } else {
          const end = findStringClauseIndex(tokens, start, ["IN", "MODE"]);
          for (const token of tokens.slice(start, end)) add("target", token.raw, "target", "INTO");
        }
      }
      const mode = findStringTopLevelTokenIndex(tokens, 2, (token, index) => token.upper === "IN"
        && ["BYTE", "CHARACTER"].includes(tokens[index + 1]?.upper)
        && tokens[index + 2]?.upper === "MODE");
      if (mode >= 0) add("mode", `${tokens[mode + 1].raw} ${tokens[mode + 2].raw}`, "mode", "MODE");
    } else if (kind === "FIND" || kind === "REPLACE") {
      buildSearchOrReplaceStringExtras({ kind, tokens, add, textAfter, clauseValue });
    }

    replaceCustomCapturedValues(values, valueEntries);
    return { stringProcessing: { statement: kind } };
  }

  function findStringClauseIndex(tokens, start, stopWords) {
    const stops = new Set((stopWords || []).map(word => String(word).toUpperCase()));
    let depth = 0;
    for (let index = start; index < tokens.length; index += 1) {
      const token = tokens[index];
      if (depth === 0 && (token.kind === "period" || stops.has(token.upper))) return index;
      if (token.raw === "(" || token.raw === "{" || token.raw === "[") depth += 1;
      if (token.raw === ")" || token.raw === "}" || token.raw === "]") depth = Math.max(0, depth - 1);
    }
    return tokens.length;
  }

  function findStringTopLevelTokenIndex(tokens, start, predicate) {
    let depth = 0;
    for (let index = start; index < tokens.length; index += 1) {
      const token = tokens[index];
      if (depth === 0 && predicate(token, index)) return index;
      if (token.raw === "(" || token.raw === "{" || token.raw === "[") depth += 1;
      if (token.raw === ")" || token.raw === "}" || token.raw === "]") depth = Math.max(0, depth - 1);
    }
    return -1;
  }

  function buildSearchOrReplaceStringExtras({ kind, tokens, add, textAfter, clauseValue }) {
    let index = 1;
    const position = kind === "REPLACE" && tokens[index] && tokens[index].upper === "SECTION";
    let occurrenceLabel = "";
    if (position) {
      index += 1;
      for (const clause of ["OFFSET", "LENGTH"]) {
        if (tokens[index] && tokens[index].upper === clause) {
          add(clause.toLowerCase(), tokens[index + 1] && tokens[index + 1].raw, clause.toLowerCase(), clause);
          index += 2;
        }
      }
      if (tokens[index] && tokens[index].upper === "OF") index += 1;
    } else {
      if (tokens[index] && ["FIRST", "ALL"].includes(tokens[index].upper)) {
        occurrenceLabel = tokens[index].raw;
        index += 1;
        if (tokens[index] && ["OCCURRENCE", "OCCURRENCES"].includes(tokens[index].upper)) {
          occurrenceLabel += ` ${tokens[index].raw}`;
          index += 1;
        }
        if (tokens[index] && tokens[index].upper === "OF") {
          occurrenceLabel += ` ${tokens[index].raw}`;
          index += 1;
        }
      } else if (tokens[index] && ["OCCURRENCE", "OCCURRENCES"].includes(tokens[index].upper)) {
        occurrenceLabel = tokens[index].raw;
        index += 1;
        if (tokens[index] && tokens[index].upper === "OF") {
          occurrenceLabel += ` ${tokens[index].raw}`;
          index += 1;
        }
      } else if (tokens[index] && tokens[index].upper === "OF") {
        index += 1;
      }
      if (tokens[index] && ["SUBSTRING", "PCRE", "REGEX"].includes(tokens[index].upper)) {
        add("patternType", tokens[index].raw, "pattern-type", "Pattern type");
        index += 1;
      }
      const pattern = textAfter(index, ["IN"]);
      add("pattern", pattern.value, "pattern", occurrenceLabel || "Pattern");
      index = pattern.end;
    }

    if (tokens[index] && tokens[index].upper === "IN") index += 1;
    let section = false;
    if (tokens[index] && tokens[index].upper === "SECTION") {
      section = true;
      index += 1;
      for (const clause of ["OFFSET", "LENGTH"]) {
        if (tokens[index] && tokens[index].upper === clause) {
          add(`section${clause[0]}${clause.slice(1).toLowerCase()}`, tokens[index + 1] && tokens[index + 1].raw, `section-${clause.toLowerCase()}`, clause);
          index += 2;
        }
      }
      if (tokens[index] && tokens[index].upper === "OF") index += 1;
    }

    if (tokens[index] && tokens[index].upper === "TABLE") {
      index += 1;
      const source = clauseValue(index, ["FROM", "TO", "WITH", "IN", "REPLACEMENT", "MATCH", "RESULTS", "SUBMATCHES", "RESPECTING", "IGNORING"]);
      add("table", source.value, "table", "IN TABLE");
      index = source.end;
      const from = findStringTopLevelTokenIndex(tokens, index, (token) => token.upper === "FROM");
      const to = findStringTopLevelTokenIndex(tokens, index, (token) => token.upper === "TO");
      if (from >= 0 && (to < 0 || from < to)) {
        const fromValue = clauseValue(from + 1, ["OFFSET", "TO", "WITH", "IN", "REPLACEMENT", "MATCH", "RESULTS", "SUBMATCHES", "RESPECTING", "IGNORING"]);
        add("from", fromValue.value, "from", "FROM");
        const fromOffset = findStringTopLevelTokenIndex(tokens, fromValue.end, (token) => token.upper === "OFFSET");
        if (fromOffset >= 0 && (to < 0 || fromOffset < to)) {
          const offsetValue = clauseValue(fromOffset + 1, ["TO", "WITH", "IN", "REPLACEMENT", "MATCH", "RESULTS", "SUBMATCHES", "RESPECTING", "IGNORING"]);
          add("fromOffset", offsetValue.value, "from-offset", "OFFSET");
        }
      }
      if (to >= 0) {
        const toValue = clauseValue(to + 1, ["OFFSET", "WITH", "IN", "REPLACEMENT", "MATCH", "RESULTS", "SUBMATCHES", "RESPECTING", "IGNORING"]);
        add("to", toValue.value, "to", "TO");
        const toOffset = findStringTopLevelTokenIndex(tokens, toValue.end, (token) => token.upper === "OFFSET");
        if (toOffset >= 0) {
          const offsetValue = clauseValue(toOffset + 1, ["WITH", "IN", "REPLACEMENT", "MATCH", "RESULTS", "SUBMATCHES", "RESPECTING", "IGNORING"]);
          add("toOffset", offsetValue.value, "to-offset", "OFFSET");
        }
      }
    } else {
      const source = clauseValue(index, ["WITH", "IN", "REPLACEMENT", "MATCH", "RESULTS", "SUBMATCHES", "RESPECTING", "IGNORING"]);
      add("source", source.value, "source", "IN");
      index = source.end;
    }

    if (kind === "REPLACE") {
      const withIndex = findStringTopLevelTokenIndex(tokens, index, (token) => token.upper === "WITH");
      if (withIndex >= 0) {
        const replacement = clauseValue(withIndex + 1, ["IN", "REPLACEMENT", "RESULTS"]);
        add("replacement", replacement.value, "replacement", "WITH");
        index = withIndex;
      }
    }
    const mode = findStringTopLevelTokenIndex(tokens, index, (token) => token.upper === "MODE");
    if (mode >= 0) add("mode", tokens[mode - 1] && `${tokens[mode - 1].raw} MODE`, "mode", "MODE");

    const clauses = kind === "FIND"
      ? [["MATCH", "COUNT", "matchCount"], ["MATCH", "LINE", "matchLine"], ["MATCH", "OFFSET", "matchOffset"], ["MATCH", "LENGTH", "matchLength"]]
      : [["REPLACEMENT", "COUNT", "replacementCount"], ["REPLACEMENT", "LINE", "replacementLine"], ["REPLACEMENT", "OFFSET", "replacementOffset"], ["REPLACEMENT", "LENGTH", "replacementLength"]];
    for (const [first, second, name] of clauses) {
      const clauseIndex = findStringTopLevelTokenIndex(tokens, index, (token, tokenIndex) => (
        token.upper === first && tokens[tokenIndex + 1]?.upper === second
      ));
      if (clauseIndex >= 0) add(name, tokens[clauseIndex + 2] && tokens[clauseIndex + 2].raw, name.replace(/[A-Z]/g, m => `-${m.toLowerCase()}`), `${first} ${second}`);
    }
    const results = findStringTopLevelTokenIndex(tokens, index, (token) => token.upper === "RESULTS");
    if (results >= 0) add("results", tokens[results + 1] && tokens[results + 1].raw, "results", "RESULTS");
    const submatches = findStringTopLevelTokenIndex(tokens, index, (token) => token.upper === "SUBMATCHES");
    if (submatches >= 0) {
      const submatchesEnd = findStringClauseIndex(tokens, submatches + 1, ["RESPECTING", "IGNORING", "RESULTS"]);
      for (const token of tokens.slice(submatches + 1, submatchesEnd)) {
        if (token.kind !== "period") add("submatch", token.raw, "submatch", "SUBMATCHES");
      }
    }
    const caseIndex = findStringTopLevelTokenIndex(tokens, index, (token) => ["RESPECTING", "IGNORING"].includes(token.upper));
    if (caseIndex >= 0) add("case", `${tokens[caseIndex].raw} CASE`, "case", "CASE");
    if (position) add("variant", "SECTION", "variant", "Variant");
    else if (section) add("variant", "SECTION", "variant", "Variant");
  }

  function buildPerformCallExtras({ raw, values }) {
    const map = valuesToFirstValueMap(values);
    const formRaw = String(map.form || "").trim();
    const staticExternalCall = /^([^\s(]+)\(([^()]*)\)$/.exec(formRaw);
    const dynamicSubroutineCall = /^\(\s*[^()]+\s*\)$/.test(formRaw);
    const rawWords = tokenize(raw).map((token) => token.upper);
    const ifFoundIndex = rawWords.findIndex((word, index) => word === "IF" && rawWords[index + 1] === "FOUND");
    const firstParameterIndex = rawWords.findIndex((word) => ["USING", "CHANGING", "TABLES"].includes(word));
    const ifFoundBeforeParameters = ifFoundIndex >= 0
      && (firstParameterIndex < 0 || ifFoundIndex < firstParameterIndex);
    const ifFound = ifFoundBeforeParameters
      && Boolean(map.program || staticExternalCall || dynamicSubroutineCall);

    const performCall = {
      form: staticExternalCall ? staticExternalCall[1] : (map.form || ""),
      program: map.program || (staticExternalCall ? staticExternalCall[2] : ""),
      ifFound,
      using: parsePerformArgumentTokens(map.usingRaw || "").map((value) => ({ value })),
      changing: parsePerformArgumentTokens(map.changingRaw || "").map((value) => ({ value })),
      tables: parsePerformArgumentTokens(map.tablesRaw || "").map((value) => ({ value }))
    };
    if (map.level) performCall.level = map.level;
    if (/\bON\s+COMMIT\b/i.test(raw || "")) performCall.onCommit = true;
    if (/\bON\s+ROLLBACK\b/i.test(raw || "")) performCall.onRollback = true;
    return { performCall };
  }

  function buildSubmitExtras({ raw, values }) {
    const map = valuesToFirstValueMap(values);
    const operand = (name) => {
      const entry = getFirstValueEntry(values, name);
      return entry ? { value: entry.value || "", valueRef: entry.declRef || "", valueDecl: entry.decl || null } : null;
    };
    const withEntries = getValueEntryList(values, "withRaw").map((entry) => ({
      value: entry.value || "",
      valueRef: entry.declRef || "",
      valueDecl: entry.decl || null
    }));
    const words = tokenize(raw).map((token) => token.upper);
    return {
      submit: {
        program: map.program || "",
        viaSelectionScreen: words.includes("VIA") && words.includes("SELECTION-SCREEN"),
        selectionSet: operand("selectionSet"),
        with: withEntries,
        freeSelections: operand("freeSelections"),
        selectionTable: operand("selectionTable"),
        lineSize: operand("lineSize"),
        lineCount: operand("lineCount"),
        destination: operand("destination"),
        spoolParameters: operand("spoolParameters"),
        archiveParameters: operand("archiveParameters"),
        job: operand("job"),
        jobNumber: operand("jobNumber"),
        andReturn: /\bAND\s+RETURN\b/i.test(raw || ""),
        withoutSpoolDynpro: /\bWITHOUT\s+SPOOL\s+DYNPRO\b/i.test(raw || "")
      }
    };
  }

  function buildIfConditionExtras({ raw, values }) {
    const map = valuesToFirstValueMap(values);
    const parts = extractStatementConditionParts(raw, map.condition || "");
    const ifCondition = {
      conditionRaw: parts.conditionRaw,
      conditions: parseConditionClauses(parts.conditionRaw, { allowImplicitAnd: false })
    };
    if (parts.prefixRaw) ifCondition.prefixRaw = parts.prefixRaw;
    if (parts.suffixRaw) ifCondition.suffixRaw = parts.suffixRaw;
    return { ifCondition };
  }

  function extractStatementConditionParts(raw, capturedCondition) {
    const source = String(capturedCondition || "").trim();
    if (!source) return { conditionRaw: "", prefixRaw: "", suffixRaw: "" };
    const statement = String(raw || "").trim();
    const first = statement.match(/^([A-Z][A-Z-]*)\b/i)?.[1]?.toUpperCase() || "";
    if (first === "ASSERT") {
      const token = findAssertConditionKeyword(source);
      if (token) {
        return {
          conditionRaw: source.slice(token.offsetEnd).replace(/\.\s*$/, "").trim(),
          prefixRaw: source.slice(0, token.offsetStart).trim(),
          suffixRaw: ""
        };
      }
    }
    if (first === "WHILE") {
      const token = findWhileVaryKeyword(source);
      if (token) {
        return {
          conditionRaw: source.slice(0, token.offsetStart).replace(/\.\s*$/, "").trim(),
          prefixRaw: "",
          suffixRaw: source.slice(token.offsetStart).replace(/\.\s*$/, "").trim()
        };
      }
    }
    return { conditionRaw: source.replace(/\.\s*$/, "").trim(), prefixRaw: "", suffixRaw: "" };
  }

  function findAssertConditionKeyword(source) {
    const tokens = lexAbapSource(String(source || "")).tokens.filter((token) => token.kind !== "comment");
    let depth = 0;
    let conditionIndex = -1;
    for (let index = 0; index < tokens.length; index += 1) {
      const token = tokens[index];
      if (depth === 0 && token.upper === "CONDITION") {
        conditionIndex = index;
        break;
      }
      if (["(", "[", "{"].includes(token.raw)) depth += 1;
      if ([")", "]", "}"].includes(token.raw)) depth = Math.max(0, depth - 1);
    }
    if (conditionIndex <= 0) return null;
    const prefix = tokens.slice(0, conditionIndex).map((token) => token.upper);
    if (!prefix.some((token) => ["ID", "SUBKEY", "FIELDS"].includes(token))) return null;
    return tokens[conditionIndex];
  }

  function findWhileVaryKeyword(source) {
    const tokens = lexAbapSource(String(source || "")).tokens.filter((token) => token.kind !== "comment");
    let depth = 0;
    for (let index = 0; index < tokens.length; index += 1) {
      if (depth !== 0 || tokens[index].upper !== "VARY") {
        if (["(", "[", "{"].includes(tokens[index].raw)) depth += 1;
        if ([")", "]", "}"].includes(tokens[index].raw)) depth = Math.max(0, depth - 1);
        continue;
      }
      const next = tokens[index + 1]?.upper || "";
      const afterNext = tokens[index + 2]?.upper || "";
      if (next && ["FROM", "NEXT"].includes(afterNext)) return tokens[index];
    }
    return null;
  }

  function buildSelectExtras({ raw, values }) {
    const map = valuesToFirstValueMap(values);
    const whereRaw = map.where || "";
    const havingRaw = map.having || "";
    const intoTargets = parseSelectIntoTargets(map.into || "");
    const groupByRaw = extractTopLevelClauseRaw(raw, ["GROUP", "BY"], ["HAVING", "ORDER", "UP", "INTO", "APPENDING", "UNION", "FOR", "OFFSET", "PACKAGE"]);
    if (groupByRaw) {
      const groupByEntry = getFirstValueEntry(values, "groupBy");
      if (groupByEntry) groupByEntry.value = groupByRaw;
    }

    return {
      select: {
        whereRaw,
        whereConditions: parseConditionClauses(whereRaw, { allowImplicitAnd: false }),
        havingRaw,
        havingConditions: parseConditionClauses(havingRaw, { allowImplicitAnd: false }),
        groupByRaw,
        upTo: map.upTo || "",
        offset: map.offset || "",
        packageSize: map.packageSize || "",
        intoTargets
      }
    };
  }

  function buildWhenExtras({ raw }) {
    const alternatives = splitWhenAlternatives(raw).map((value) => ({
      name: "alternative",
      value,
      label: "alternative",
      userDesc: "",
      codeDesc: ""
    }));
    return {
      when: {
        alternatives,
        isOthers: alternatives.length === 1 && String(alternatives[0].value || "").trim().toUpperCase() === "OTHERS",
        isType: /^\s*WHEN\s+TYPE\b/i.test(String(raw || ""))
      }
    };
  }

  function parseSelectIntoTargets(raw) {
    const text = String(raw || "").trim();
    const inner = getWrappedParenthesizedInner(text);
    if (inner === null) {
      return [];
    }
    if (!inner) {
      return [];
    }
    return splitByCommaOutsideQuotes(inner).map((value) => String(value || "").trim()).filter(Boolean).map((value) => ({
      name: "intoTarget",
      value,
      label: "into",
      userDesc: "",
      codeDesc: ""
    }));
  }

  function getWrappedParenthesizedInner(value) {
    const text = String(value || "").trim();
    const tokens = lexAbapSource(text).tokens.filter((token) => token.kind !== "comment");
    if (!tokens.length || tokens[0].raw !== "(") {
      return null;
    }
    let depth = 0;
    let close = null;
    for (const token of tokens) {
      if (token.raw === "(") depth += 1;
      else if (token.raw === ")") {
        depth -= 1;
        if (depth === 0) {
          close = token;
          break;
        }
      }
    }
    if (!close || close !== tokens[tokens.length - 1]) {
      return null;
    }
    return text.slice(tokens[0].offsetEnd, close.offsetStart).trim();
  }

  function splitWhenAlternatives(raw) {
    const source = String(raw || "");
    const tokens = lexAbapSource(source).tokens.filter((token) => token.kind !== "comment");
    const whenIndex = tokens.findIndex((token) => token.upper === "WHEN");
    if (whenIndex < 0) {
      return [];
    }
    const start = tokens[whenIndex].offsetEnd;
    const last = tokens.at(-1);
    const end = last && last.kind === "period" ? last.offsetStart : source.length;
    const parts = [];
    let cursor = start;
    let depth = 0;
    for (const token of tokens.slice(whenIndex + 1)) {
      if (token.offsetStart >= end) break;
      if (token.raw === "(" || token.raw === "[" || token.raw === "{") depth += 1;
      else if (token.raw === ")" || token.raw === "]" || token.raw === "}") depth = Math.max(0, depth - 1);
      else if (token.upper === "OR" && depth === 0) {
        const part = source.slice(cursor, token.offsetStart).trim();
        if (part) parts.push(part);
        cursor = token.offsetEnd;
      }
    }
    const tail = source.slice(cursor, end).trim();
    if (tail) parts.push(tail);
    return parts;
  }

  function tokenizeSqlClauses(source) {
    const parts = [];
    let start = 0;
    let depth = 0;
    for (const token of lexAbapSource(source).tokens) {
      if (token.raw === "(" && depth++ === 0) {
        parts.push(...tokenize(source.slice(start, token.offsetStart)));
        start = token.offsetStart;
      } else if (token.raw === ")" && --depth === 0) {
        const raw = source.slice(start, token.offsetEnd);
        parts.push({ raw, upper: raw.toUpperCase() });
        start = token.offsetEnd;
      }
    }
    return parts.concat(tokenize(source.slice(start)));
  }

  function extractTopLevelClauseRaw(raw, phraseWords, stopWords) {
    const source = String(raw || "");
    const tokens = lexAbapSource(source).tokens.filter((token) => token.kind !== "comment");
    const phrase = (phraseWords || []).map((word) => String(word).toUpperCase());
    const stops = new Set((stopWords || []).map((word) => String(word).toUpperCase()));
    let depth = 0;
    let startIndex = -1;
    let endIndex = tokens.length;
    for (let index = 0; index < tokens.length; index += 1) {
      const token = tokens[index];
      if (depth === 0 && startIndex < 0 && phrase.every((word, offset) => tokens[index + offset] && tokens[index + offset].upper === word)) {
        startIndex = index + phrase.length;
        index += phrase.length - 1;
        continue;
      }
      if (depth === 0 && startIndex >= 0 && (token.kind === "period" || stops.has(token.upper))) {
        endIndex = index;
        break;
      }
      if (token.raw === "(" || token.raw === "{" || token.raw === "[") depth += 1;
      if (token.raw === ")" || token.raw === "}" || token.raw === "]") depth = Math.max(0, depth - 1);
    }
    if (startIndex < 0 || !tokens[startIndex] || endIndex <= startIndex) return "";
    return source.slice(tokens[startIndex].offsetStart, tokens[endIndex - 1].offsetEnd).trim();
  }

  function buildReadTableExtras({ values }) {
    const map = valuesToFirstValueMap(values);
    const withKeyRaw = map.withKey || "";
    const withTableKeyRaw = map.withTableKey || "";

    const normalizedWithTableKey = normalizeReadTableKeyConditionSource(withTableKeyRaw);
    const conditionSource = withTableKeyRaw ? normalizedWithTableKey : withKeyRaw;

    return {
      readTable: {
        itab: map.itab || "",
        index: map.index || "",
        into: map.into || "",
        assigning: map.assigning || "",
        refInto: map.refInto || "",
        usingKey: map.usingKey || "",
        whereRaw: map.where || "",
        whereConditions: parseConditionClauses(map.where || "", { allowImplicitAnd: false }),
        withKeyRaw,
        withTableKeyRaw,
        conditions: parseConditionClauses(conditionSource, { allowImplicitAnd: true })
      }
    };
  }

  function buildLoopAtItabExtras({ raw, values }) {
    const meshPath = parseLoopMeshPath(raw);
    normalizeLoopMeshCaptures(raw, meshPath, values);
    const map = valuesToFirstValueMap(values);
    const whereRaw = map.where || "";
    const groupByRaw = map.groupBy || "";
    const groupResult = parseLoopGroupResult(raw, values);
    const groupTokens = tokenize(groupByRaw).filter((token) => !isQuotedLoopToken(token.raw));
    const groupOrderToken = groupTokens.find((token) => ["ASCENDING", "DESCENDING"].includes(token.upper));
    const groupIndex = hasLoopTokenSequence(groupTokens, ["GROUP", "INDEX"]) ? "GROUP INDEX" : "";
    const groupSize = hasLoopTokenSequence(groupTokens, ["GROUP", "SIZE"]) ? "GROUP SIZE" : "";
    const dynamicWhere = isDynamicLoopWhere(whereRaw) ? String(whereRaw).trim() : "";
    const transportingNoFields = hasLoopTokenSequence(tokenize(raw), ["TRANSPORTING", "NO", "FIELDS"]);
    const screenLoop = String(map.itab || "").toUpperCase() === "SCREEN";
    const implicitResult = Boolean(
      /^\s*LOOP\s+AT\b/i.test(raw)
      && !screenLoop
      && !transportingNoFields
      && !map.into
      && !map.assigning
      && !map.refInto
      && !groupByRaw
    );
    appendLoopValue(values, "meshPath", meshPath, "mesh-path");
    appendLoopValue(values, "dynamicWhere", dynamicWhere, "dynamic-where");

    return {
      loopAtItab: {
        itab: map.itab || "",
        into: getLoopLineResultValue(raw, groupByRaw, "into", map.into),
        assigning: getLoopLineResultValue(raw, groupByRaw, "assigning", map.assigning),
        refInto: getLoopLineResultValue(raw, groupByRaw, "refInto", map.refInto),
        from: map.from || "",
        to: map.to || "",
        step: map.step || "",
        cursor: map.cursor || "",
        controlName: map.controlName || "",
        usingKey: map.usingKey || "",
        group: map.group || "",
        isGroupLoop: Boolean(map.group),
        groupByRaw,
        groupResult: groupResult.value,
        groupResultType: groupResult.type,
        groupOrder: groupOrderToken ? groupOrderToken.upper : "",
        asText: hasLoopTokenSequence(groupTokens, ["AS", "TEXT"]),
        withoutMembers: hasLoopTokenSequence(groupTokens, ["WITHOUT", "MEMBERS"]),
        groupIndex,
        groupSize,
        meshPath,
        screenLoop,
        implicitResult,
        obsoleteShortForm: implicitResult,
        transportingNoFields,
        whereRaw,
        dynamicWhere,
        conditions: parseConditionClauses(whereRaw, { allowImplicitAnd: false })
      }
    };
  }

  function parseLoopGroupResult(raw, values) {
    const result = findLoopGroupResultParts(tokenize(String(raw || "")));
    if (!result) {
      return { type: "", value: "" };
    }
    const entry = getLastLoopValue(values && values[result.sourceName]);
    appendLoopValue(values, "groupResult", result.value, "group-result", entry);
    return { type: result.type, value: result.value };
  }

  function normalizeLoopMeshCaptures(raw, meshPath, values) {
    if (!meshPath || !values || !values.itab) {
      return;
    }
    const itab = getLastLoopValue(values.itab);
    if (itab && typeof itab === "object") {
      itab.value = meshPath;
    }
    const closeIndex = meshPath.lastIndexOf("]");
    const suffix = closeIndex >= 0 ? String(raw || "").slice(String(raw || "").indexOf(meshPath) + meshPath.length) : "";
    const outerWhere = suffix.match(/\bWHERE\s+(.+?)(?=\s+(?:GROUP\s+BY|INTO|ASSIGNING|REFERENCE\s+INTO|USING\s+KEY|FROM|TO|STEP)\b|\s*\.?$)/i);
    if (outerWhere) {
      values.where = { name: "where", value: outerWhere[1].trim(), label: "where", userDesc: "", codeDesc: "" };
    } else {
      delete values.where;
    }
    const outerUsingKey = suffix.match(/\bUSING\s+KEY\s+([^\s.]+)/i);
    if (outerUsingKey) {
      values.usingKey = { name: "usingKey", value: outerUsingKey[1], label: "using-key", userDesc: "", codeDesc: "" };
    } else {
      delete values.usingKey;
    }
  }

  function getLoopLineResultValue(raw, groupByRaw, name, value) {
    if (!groupByRaw) {
      return value || "";
    }
    const groupByIndex = String(raw || "").search(/\bGROUP\s+BY\b/i);
    const linePrefix = groupByIndex >= 0 ? String(raw || "").slice(0, groupByIndex) : String(raw || "");
    const marker = name === "refInto" ? "REFERENCE\\s+INTO" : name.toUpperCase();
    if (!new RegExp(`\\b${marker}\\b`, "i").test(linePrefix)) {
      return "";
    }
    return value || "";
  }

  function hasLoopTokenSequence(tokens, expected) {
    for (let index = 0; index <= tokens.length - expected.length; index += 1) {
      if (expected.every((token, offset) => tokens[index + offset].upper === token)) {
        return true;
      }
    }
    return false;
  }

  function isQuotedLoopToken(raw) {
    return /^[\'`|]/.test(String(raw || ""));
  }

  function isDynamicLoopWhere(whereRaw) {
    const text = String(whereRaw || "").trim();
    if (!/^\([^()]+\)$/.test(text)) {
      return false;
    }
    return /^[A-Za-z_][A-Za-z0-9_]*(?:-[A-Za-z_][A-Za-z0-9_]*)?$|^<[^>]+>$/.test(text.slice(1, -1).trim());
  }

  function parseLoopMeshPath(raw) {
    const text = String(raw || "");
    const startMatch = text.match(/^\s*LOOP\s+AT\s+/i);
    if (!startMatch) {
      return "";
    }
    const start = startMatch[0].length;
    let bracketDepth = 0;
    let quote = "";
    for (let index = start; index < text.length; index += 1) {
      const char = text[index];
      const next = text[index + 1] || "";
      if (quote) {
        if (char === quote && next === quote) {
          index += 1;
        } else if (char === quote) {
          quote = "";
        }
        continue;
      }
      if (["'", "`", "|"].includes(char)) {
        quote = char;
        continue;
      }
      if (char === "[") {
        bracketDepth += 1;
        continue;
      }
      if (char === "]") {
        bracketDepth = Math.max(0, bracketDepth - 1);
        continue;
      }
      if (bracketDepth === 0 && /\s/.test(char)) {
        const addition = text.slice(index).match(/^\s+(?:INTO|ASSIGNING|REFERENCE\s+INTO|TRANSPORTING|WHERE|FROM|TO|USING\s+KEY|GROUP\s+BY|CURSOR|WITH\s+CONTROL)\b/i);
        if (addition) {
          const candidate = text.slice(start, index).trim();
          return /\\/.test(candidate) && candidate.includes("[") ? candidate : "";
        }
      }
      if (bracketDepth === 0 && char === ".") {
        const candidate = text.slice(start, index).trim();
        return /\\/.test(candidate) && candidate.includes("[") ? candidate : "";
      }
    }
    const candidate = text.slice(start).replace(/\.\s*$/, "").trim();
    return /\\/.test(candidate) && candidate.includes("[") ? candidate : "";
  }

  function getLastLoopValue(value) {
    if (Array.isArray(value)) {
      return value.length ? value[value.length - 1] : null;
    }
    return value && typeof value === "object" ? value : null;
  }

  function appendLoopValue(values, name, value, label, sourceEntry) {
    if (!values || !name || !value || values[name]) {
      return;
    }
    values[name] = {
      ...(sourceEntry && typeof sourceEntry === "object" ? sourceEntry : {}),
      name,
      value,
      label,
      userDesc: sourceEntry && sourceEntry.userDesc || "",
      codeDesc: sourceEntry && sourceEntry.codeDesc || ""
    };
  }

  function buildModifyItabExtras({ values }) {
    const map = valuesToFirstValueMap(values);
    const whereRaw = map.where || "";

    return {
      modifyItab: {
        itab: map.itab || map.itabOrDbtab || "",
        from: map.from || "",
        index: map.index || "",
        usingKey: map.usingKey || "",
        transporting: map.transporting || "",
        whereRaw,
        conditions: parseConditionClauses(whereRaw, { allowImplicitAnd: false })
      }
    };
  }

  function buildDeleteItabExtras({ values }) {
    const map = valuesToFirstValueMap(values);
    const whereRaw = map.where || "";

    return {
      deleteItab: {
        target: map.target || "",
        from: map.from || "",
        to: map.to || "",
        step: map.step || "",
        index: map.index || "",
        usingKey: map.usingKey || "",
        withTableKey: map.withTableKey || "",
        whereRaw,
        conditions: parseConditionClauses(whereRaw, { allowImplicitAnd: false })
      }
    };
  }

  function getCustomValueCodeDesc(values) {
    const entries = [];
    if (Array.isArray(values)) {
      entries.push(...values);
    } else if (values && typeof values === "object") {
      for (const entryOrList of Object.values(values)) {
        if (Array.isArray(entryOrList)) {
          entries.push(...entryOrList);
        } else {
          entries.push(entryOrList);
        }
      }
    }
    const entry = entries.find((item) => item && typeof item.codeDesc === "string");
    return entry ? String(entry.codeDesc || "") : "";
  }

  function replaceCustomCapturedValues(values, entries) {
    if (!values || typeof values !== "object" || Array.isArray(values)) {
      return;
    }
    for (const key of Object.keys(values)) {
      delete values[key];
    }
    const grouped = groupEntriesByKey(entries, "name");
    for (const [key, entryOrList] of Object.entries(grouped)) {
      values[key] = entryOrList;
    }
  }

  function makeCustomValueEntry(name, value, label, codeDesc) {
    const text = String(value === undefined || value === null ? "" : value).trim();
    if (!text) {
      return null;
    }
    return {
      name,
      value: text,
      label: label || name,
      userDesc: "",
      codeDesc: String(codeDesc || "")
    };
  }

  function getMessageClauseAt(tokens, index) {
    const upper = tokens[index] ? String(tokens[index].upper || "") : "";
    const nextUpper = tokens[index + 1] ? String(tokens[index + 1].upper || "") : "";
    if (upper === "DISPLAY" && nextUpper === "LIKE") {
      return { key: "displayLike", length: 2 };
    }
    const clauseKeys = {
      ID: "id",
      TYPE: "messageType",
      NUMBER: "number",
      WITH: "with",
      INTO: "into",
      RAISING: "raising"
    };
    return clauseKeys[upper] ? { key: clauseKeys[upper], length: 1 } : null;
  }

  function buildMessageExtras({ raw, values }) {
    const tokens = tokenize(raw);
    const codeDesc = getCustomValueCodeDesc(values);
    const model = {
      mode: "direct",
      message: "",
      id: "",
      messageType: "",
      number: "",
      with: [],
      displayLike: "",
      into: "",
      raising: ""
    };
    const valueEntries = [];
    let index = 1;

    const first = tokens[index] ? String(tokens[index].raw || "").trim() : "";
    const shorthand = first.match(/^([A-Za-z])(\d{3})\(([^()]+)\)$/);
    const reference = first.match(/^([A-Za-z])(\d{3})$/);
    if (shorthand) {
      model.mode = "shorthand";
      model.message = first;
      model.messageType = shorthand[1].toUpperCase();
      model.number = shorthand[2];
      model.id = String(shorthand[3] || "").trim();
      index += 1;
    } else if (reference) {
      model.mode = "reference";
      model.message = first;
      model.messageType = reference[1].toUpperCase();
      model.number = reference[2];
      index += 1;
    } else if (first && !getMessageClauseAt(tokens, index)) {
      model.message = first;
      index += 1;
    } else {
      model.mode = "id-type-number";
    }

    while (index < tokens.length) {
      const clause = getMessageClauseAt(tokens, index);
      if (!clause) {
        index += 1;
        continue;
      }
      index += clause.length;
      if (clause.key === "with") {
        const operands = [];
        while (index < tokens.length && !getMessageClauseAt(tokens, index)) {
          if (operands.length < 4) {
            operands.push(String(tokens[index].raw || "").trim());
          }
          index += 1;
        }
        model.with = operands.filter(Boolean).map((value) => ({ value }));
        continue;
      }
      const token = tokens[index];
      if (token) {
        model[clause.key] = String(token.raw || "").trim();
        index += 1;
      }
    }

    const addValue = (name, value, label) => {
      const entry = makeCustomValueEntry(name, value, label, codeDesc);
      if (entry) {
        valueEntries.push(entry);
      }
    };
    addValue("message", model.message, "message");
    addValue("id", model.id, "id");
    addValue("messageType", model.messageType, "message-type");
    addValue("number", model.number, "number");
    addValue("withRaw", model.with.map((entry) => entry.value).join(" "), "with");
    addValue("displayLike", model.displayLike, "display-like");
    addValue("into", model.into, "into");
    addValue("raising", model.raising, "raising");
    replaceCustomCapturedValues(values, valueEntries);

    return { message: model };
  }

  function getWriteFormatSpecAt(tokens, index) {
    const upper = tokens[index] ? String(tokens[index].upper || "") : "";
    const nextUpper = tokens[index + 1] ? String(tokens[index + 1].upper || "") : "";
    const thirdUpper = tokens[index + 2] ? String(tokens[index + 2].upper || "") : "";
    if (upper === "USING" && nextUpper === "EDIT" && thirdUpper === "MASK") {
      return { keyword: "USING EDIT MASK", keywordLength: 3, hasValue: true };
    }
    const flagKeywords = new Set([
      "NO-GAP",
      "LEFT-JUSTIFIED",
      "RIGHT-JUSTIFIED",
      "CENTERED",
      "NO-ZERO",
      "NO-SIGN",
      "NO-GROUPING"
    ]);
    if (flagKeywords.has(upper)) {
      return { keyword: upper, keywordLength: 1, hasValue: false };
    }
    const valueKeywords = new Set(["UNDER", "CURRENCY", "DECIMALS", "EXPONENT", "ROUND", "UNIT"]);
    return valueKeywords.has(upper)
      ? { keyword: upper, keywordLength: 1, hasValue: true }
      : null;
  }

  function parseWritePositionToken(rawToken) {
    let text = String(rawToken || "").trim();
    let newLine = false;
    if (text.startsWith("/")) {
      newLine = true;
      text = text.slice(1).trim();
    }
    if (!text) {
      return { newLine, column: "", length: "" };
    }
    const match = text.match(/^([^()]*)?(?:\(([^()]*)\))?$/);
    if (!match) {
      return null;
    }
    const hasLength = text.includes("(");
    return {
      newLine,
      column: hasLength ? String(match[1] || "").trim() : text,
      length: hasLength ? String(match[2] || "").trim() : ""
    };
  }

  function buildWriteExtras({ raw, values }) {
    const tokens = tokenize(raw);
    const codeDesc = getCustomValueCodeDesc(values);
    const model = {
      output: "",
      destination: "",
      newLine: false,
      position: { column: "", length: "" },
      format: []
    };
    const valueEntries = [];
    let index = 1;
    let sawAt = false;
    let positionRaw = "";

    if (tokens[index] && tokens[index].upper === "AT") {
      sawAt = true;
      index += 1;
    }

    const firstPositionToken = tokens[index] ? String(tokens[index].raw || "").trim() : "";
    if (firstPositionToken.startsWith("/")) {
      const parsed = parseWritePositionToken(firstPositionToken);
      if (parsed) {
        model.newLine = parsed.newLine;
        model.position.column = parsed.column;
        model.position.length = parsed.length;
        positionRaw = firstPositionToken;
        index += 1;
        if (sawAt && firstPositionToken === "/" && tokens[index]) {
          const nextTokenStartsClause = tokens[index + 1]
            && (tokens[index + 1].upper === "TO" || getWriteFormatSpecAt(tokens, index + 1));
          const hasSeparateOutput = Boolean(tokens[index + 1] && !nextTokenStartsClause);
          const followingRaw = String(tokens[index].raw || "").trim();
          const following = hasSeparateOutput ? parseWritePositionToken(followingRaw) : null;
          if (following) {
            model.position.column = following.column;
            model.position.length = following.length;
            positionRaw = `/${followingRaw}`;
            index += 1;
          }
        }
      }
    } else if (sawAt && firstPositionToken) {
      const parsed = parseWritePositionToken(firstPositionToken);
      if (parsed) {
        model.position.column = parsed.column;
        model.position.length = parsed.length;
        positionRaw = firstPositionToken;
        index += 1;
      }
    } else if (
      /^(?:\d+(?:\(\d+\))?|\(\d+\))$/.test(firstPositionToken)
      && tokens[index + 1]
      && tokens[index + 1].upper !== "TO"
      && !getWriteFormatSpecAt(tokens, index + 1)
    ) {
      const parsed = parseWritePositionToken(firstPositionToken);
      if (parsed) {
        model.position.column = parsed.column;
        model.position.length = parsed.length;
        positionRaw = firstPositionToken;
        index += 1;
      }
    }

    if (tokens[index]) {
      model.output = String(tokens[index].raw || "").trim();
      index += 1;
    }

    const formatRawParts = [];
    while (index < tokens.length) {
      if (tokens[index].upper === "TO") {
        if (tokens[index + 1]) {
          model.destination = String(tokens[index + 1].raw || "").trim();
        }
        index += 2;
        continue;
      }

      const spec = getWriteFormatSpecAt(tokens, index);
      if (!spec) {
        index += 1;
        continue;
      }
      const rawKeyword = tokens
        .slice(index, index + spec.keywordLength)
        .map((token) => token.raw)
        .join(" ");
      index += spec.keywordLength;
      const value = spec.hasValue && tokens[index] ? String(tokens[index].raw || "").trim() : "";
      if (spec.hasValue && tokens[index]) {
        index += 1;
      }
      model.format.push({ keyword: spec.keyword, value });
      formatRawParts.push([rawKeyword, value].filter(Boolean).join(" "));
    }

    const addValue = (name, value, label) => {
      const entry = makeCustomValueEntry(name, value, label, codeDesc);
      if (entry) {
        valueEntries.push(entry);
      }
    };
    addValue("output", model.output, "output");
    addValue("destination", model.destination, "to");
    addValue("position", positionRaw, "position");
    addValue("formatRaw", formatRawParts.join(" "), "format");
    replaceCustomCapturedValues(values, valueEntries);

    return { write: model };
  }

  function augmentCustomStatementKeywords(keywords, objectType, extras, tokens) {
    if (String(objectType || "").toUpperCase() === "CALL_METHOD" && extras && extras.callMethod) {
      const callMethod = extras.callMethod;
      if (!keywords["call-method"]) {
        keywords["call-method"] = { text: "CALL METHOD", label: "call-method" };
      }
      if (callMethod.receiving && callMethod.receiving.length && !keywords.receiving) {
        keywords.receiving = { text: "=", label: "receiving" };
      }
    }
    if (String(objectType || "").toUpperCase() === "LOOP_AT_ITAB" && extras && extras.loopAtItab) {
      const groupResultKeyword = findLoopGroupResultKeyword(tokens);
      if (groupResultKeyword) {
        relabelLoopGroupResultKeyword(keywords, groupResultKeyword.sourceLabel, groupResultKeyword.text);
      }
      const loop = extras.loopAtItab;
      if (loop.meshPath) {
        if (!loop.whereRaw) delete keywords.where;
        else if (Array.isArray(keywords.where)) keywords.where = keywords.where[keywords.where.length - 1];
        if (!loop.usingKey) delete keywords["using-key"];
        else if (Array.isArray(keywords["using-key"])) {
          keywords["using-key"] = keywords["using-key"][keywords["using-key"].length - 1];
        }
      }
    }
    if (String(objectType || "").toUpperCase() !== "WRITE" || !extras || !extras.write) {
      return;
    }
    const position = extras.write.position && typeof extras.write.position === "object"
      ? extras.write.position
      : {};
    const hasPosition = Boolean(
      extras.write.newLine
      || String(position.column || "").trim()
      || String(position.length || "").trim()
    );
    if (!hasPosition || keywords.at) {
      return;
    }
    keywords.at = { text: extras.write.newLine ? "/" : "AT", label: "at" };
  }

  function findLoopGroupResultKeyword(tokens) {
    const result = findLoopGroupResultParts(tokens);
    return result
      ? { sourceLabel: result.sourceLabel, text: result.keywordText }
      : null;
  }

  function findLoopGroupResultParts(tokens) {
    if (!Array.isArray(tokens)) {
      return null;
    }
    let groupByIndex = -1;
    for (let index = 0; index < tokens.length - 1; index += 1) {
      if (tokens[index].upper === "GROUP" && tokens[index + 1].upper === "BY") {
        groupByIndex = index;
        break;
      }
    }
    if (groupByIndex < 0) {
      return null;
    }

    let depth = 0;
    for (let index = groupByIndex + 2; index < tokens.length; index += 1) {
      const upper = tokens[index].upper;
      if (tokens[index].raw === "(") {
        depth += 1;
        continue;
      }
      if (tokens[index].raw === ")") {
        depth = Math.max(0, depth - 1);
        continue;
      }
      if (depth !== 0) {
        continue;
      }
      if (upper === "ASSIGNING") {
        const operand = tokens[index + 1];
        if (!operand) return null;
        return { type: "assigning", sourceName: "assigning", sourceLabel: "assigning", keywordText: tokens[index].raw, value: operand.raw };
      }
      if (upper === "REFERENCE" && tokens[index + 1] && tokens[index + 1].upper === "INTO") {
        const operand = tokens[index + 2];
        if (!operand) return null;
        return { type: "reference", sourceName: "refInto", sourceLabel: "reference-into", keywordText: `${tokens[index].raw} ${tokens[index + 1].raw}`, value: operand.raw };
      }
      if (upper === "INTO") {
        const operand = tokens[index + 1];
        if (!operand) return null;
        return { type: "into", sourceName: "into", sourceLabel: "into", keywordText: tokens[index].raw, value: operand.raw };
      }
    }
    return null;
  }

  function relabelLoopGroupResultKeyword(keywords, sourceLabel, text) {
    const entries = keywords && keywords[sourceLabel];
    if (!entries) {
      return;
    }
    const list = Array.isArray(entries) ? entries.slice() : [entries];
    const index = list.map((entry) => String(entry && entry.text || "").toUpperCase()).lastIndexOf(String(text || "").toUpperCase());
    const selectedIndex = index >= 0 ? index : list.length - 1;
    const selected = { ...(list[selectedIndex] || {}), text, label: "group-result" };
    list.splice(selectedIndex, 1);
    if (list.length === 0) delete keywords[sourceLabel];
    else keywords[sourceLabel] = list.length === 1 ? list[0] : list;
    keywords.groupResult = selected;
  }

  function attachDeclarationRefs({ statements, objects, fileName }) {
    const allObjects = collectAllObjects(objects);
    const idToObject = new Map(allObjects.filter((obj) => obj && obj.id).map((obj) => [obj.id, obj]));
    const procedureBlocks = allObjects
      .filter((obj) => obj && ["FORM", "FUNCTION", "METHOD"].includes(obj.objectType))
      .filter((obj) => obj.block && obj.block.lineEnd);
    const classBlocks = allObjects
      .filter((obj) => obj && obj.objectType === "CLASS")
      .filter((obj) => obj.block && obj.block.lineEnd);

    const classInfo = buildClassInfo(allObjects);
    const scopeInfoById = buildScopeInfoById({ idToObject });

    const declByScope = new Map();
    ensureScopeMap(declByScope, 0);

    for (const obj of allObjects) {
      const scopeId = getDeclarationScopeId(obj, idToObject, procedureBlocks, classBlocks);
      const scopeInfo = scopeInfoById.get(scopeId) || buildFallbackScopeInfo(scopeId);
      const declaredNames = getDeclaredNamesFromObject(obj);
      for (const name of declaredNames) {
        addDecl(declByScope, scopeId, name, buildDeclInfoFromObject(obj, name, scopeInfo));
      }

      if (obj.objectType === "FORM" && obj.extras && obj.extras.form && Array.isArray(obj.extras.form.params)) {
        const formScopeInfo = scopeInfoById.get(obj.id) || buildFallbackScopeInfo(obj.id);
        for (const param of obj.extras.form.params) {
          if (!param || !param.name) {
            continue;
          }
          addDecl(declByScope, obj.id, param.name, {
            id: obj.id,
            objectType: "FORM_PARAM",
            name: param.name,
            file: obj.file || fileName || "",
            lineStart: param.lineStart || obj.lineStart || null,
            raw: param.raw || obj.raw || "",
            comment: param.doc ? param.doc.text || "" : "",
            scopeId: obj.id,
            scopeLabel: formScopeInfo.scopeLabel,
            scopeType: formScopeInfo.scopeType,
            scopeName: formScopeInfo.scopeName
          });
        }
      }

      if (obj.objectType === "FUNCTION" && obj.extras && obj.extras.function && Array.isArray(obj.extras.function.params)) {
        const functionScopeInfo = scopeInfoById.get(obj.id) || buildFallbackScopeInfo(obj.id);
        for (const param of obj.extras.function.params) {
          if (!param || !param.name) {
            continue;
          }
          addDecl(declByScope, obj.id, param.name, {
            id: obj.id,
            objectType: "FUNCTION_PARAM",
            name: param.name,
            file: obj.file || fileName || "",
            lineStart: param.lineStart || obj.lineStart || null,
            raw: param.raw || obj.raw || "",
            comment: param.doc ? param.doc.text || "" : "",
            scopeId: obj.id,
            scopeLabel: functionScopeInfo.scopeLabel,
            scopeType: functionScopeInfo.scopeType,
            scopeName: functionScopeInfo.scopeName
          });
        }
      }
    }

    for (const statement of statements || []) {
      const inlineNames = extractInlineDeclarations(statement.raw || "");
      if (!inlineNames.length) {
        continue;
      }

      const scopeId = getStatementScopeId(statement.lineStart, procedureBlocks, classBlocks);
      const scopeInfo = scopeInfoById.get(scopeId) || buildFallbackScopeInfo(scopeId);
      for (const name of inlineNames) {
        addDecl(declByScope, scopeId, name, {
          id: null,
          objectType: "INLINE",
          name,
          file: fileName || "",
          lineStart: statement.lineStart || null,
          raw: statement.raw || "",
          comment: statement.comment || "",
          scopeId,
          scopeLabel: scopeInfo.scopeLabel,
          scopeType: scopeInfo.scopeType,
          scopeName: scopeInfo.scopeName
        });
      }
    }

    for (const methodInfo of classInfo.methodParamsByClassAndName.values()) {
      for (const param of methodInfo.paramsByNameUpper.values()) {
        addDecl(declByScope, methodInfo.signatureId, param.name, param);
      }
    }

    const structDefs = buildStructDefsFromStatements({
      statements,
      procedureBlocks,
      classBlocks,
      scopeInfoById,
      idToObject,
      declByScope,
      fileName: fileName || ""
    });

    attachStructFieldDecls({
      allObjects,
      idToObject,
      declByScope,
      scopeInfoById,
      procedureBlocks,
      classBlocks,
      classInfo,
      fileName: fileName || "",
      structDefs
    });

    for (const obj of allObjects) {
      const resolveContext = buildResolveContext(obj, idToObject, declByScope, classInfo);
      annotateValuesWithDecls(obj.values, resolveContext);
      annotateExtrasWithDecls(obj.extras, resolveContext);
    }

    attachCallOrigins({ allObjects, idToObject, declByScope, classInfo });

    const decls = [];
    for (const scopeMap of declByScope.values()) {
      for (const decl of scopeMap.values()) {
        decls.push(decl);
      }
    }
    return decls;
  }

  function ensureStructDefScopeMap(mapByScope, scopeId) {
    if (!mapByScope.has(scopeId)) {
      mapByScope.set(scopeId, new Map());
    }
  }

  function buildStructDefsFromStatements({ statements, procedureBlocks, classBlocks, scopeInfoById, idToObject, declByScope, fileName }) {
    const dataByScope = new Map();
    const typeByScope = new Map();

    for (const statement of statements || []) {
      const startKeyword = getStatementStartKeyword(statement.raw || "");
      if (!["DATA", "TYPES", "CLASS-DATA", "STATICS", "CONSTANTS"].includes(startKeyword)) {
        continue;
      }

      const lineEntries = Array.isArray(statement.lineEntries) ? statement.lineEntries : [];
      if (!lineEntries.length) {
        continue;
      }

      const isChainedStructStatement = Boolean(statement.declarationChain);
      const structLineEntries = isChainedStructStatement
        ? statement.declarationChain.map((segment) => ({
            line: segment && segment.lineStart ? segment.lineStart : statement.lineStart,
            code: segment && segment.raw
              ? String(segment.raw).replace(new RegExp(`^\\s*${escapeRegExp(startKeyword)}\\s+`, "i"), "")
              : "",
            sourceRange: segment.statementChain?.sourceRange,
            comment: segment && segment.comment ? segment.comment : ""
          }))
        : lineEntries;

      const scopeId = getStatementScopeId(statement.lineStart, procedureBlocks, classBlocks);
      const scopeInfo = scopeInfoById.get(scopeId) || buildFallbackScopeInfo(scopeId);

      const defs = parseStructDefsFromLineEntries({
        kind: startKeyword,
        lineEntries: structLineEntries,
        leadingComments: isChainedStructStatement
          ? []
          : (Array.isArray(statement.leadingComments) ? statement.leadingComments : []),
        fileName: fileName || "",
        scopeId,
        scopeInfo
      });

      const target = startKeyword === "TYPES" ? typeByScope : dataByScope;
      ensureStructDefScopeMap(target, scopeId);
      const scopeMap = target.get(scopeId);

      for (const def of defs) {
        if (!def || !def.nameUpper) {
          continue;
        }
        if (!scopeMap.has(def.nameUpper)) {
          scopeMap.set(def.nameUpper, def);
        }
      }
    }

    expandNamedStructFields(dataByScope, typeByScope, { idToObject, classBlocks, declByScope });
    return { dataByScope, typeByScope };
  }

  function parseStructDefsFromLineEntries({ kind, lineEntries, leadingComments, fileName, scopeId, scopeInfo }) {
    const defs = [];
    let current = null;
    const stack = [];
    const leadingText = Array.isArray(leadingComments)
      ? leadingComments.filter(Boolean).join(" ").trim()
      : "";

    function currentNestedPrefix() {
      if (stack.length <= 1) {
        return "";
      }
      return stack
        .slice(1)
        .map((ctx) => ctx.name)
        .filter(Boolean)
        .join("-");
    }

    function addField(path, info) {
      if (!current || !path) {
        return;
      }

      const normalized = normalizeIdentifierCandidate(path);
      if (!normalized) {
        return;
      }

      const pathUpper = normalized.toUpperCase();
      if (!current.fields.has(pathUpper)) {
        const typeName = normalizeIdentifierCandidate(info && info.typeName);
        current.fields.set(pathUpper, {
          path: normalized,
          pathUpper,
          typeName,
          typeNameUpper: typeName ? typeName.toUpperCase() : "",
          file: fileName || "",
          lineStart: info && info.lineStart ? info.lineStart : null,
          sourceRange: info.sourceRange,
          raw: info && info.raw ? info.raw : "",
          comment: info && info.comment ? info.comment : ""
        });
      }
    }

    for (const entry of lineEntries) {
      const code = String(entry && entry.code ? entry.code : "").trim();
      if (!code) {
        continue;
      }

      const comment = entry && entry.comment ? String(entry.comment || "") : "";
      const lineStart = entry && entry.line ? Number(entry.line || 0) || null : null;

      const withoutDot = code.replace(/\.$/, "").trim();
      const segments = splitByCommaOutsideQuotes(withoutDot)
        .map((segment) => segment.trim())
        .filter(Boolean);

      for (const segment of segments) {
        const marker = parseStructMarker(segment);
        if (marker && marker.kind === "BEGIN") {
          const name = normalizeIdentifierCandidate(marker.name);
          if (!name) {
            continue;
          }
          const nameUpper = name.toUpperCase();

          if (!stack.length) {
            current = {
              kind,
              name,
              nameUpper,
              file: fileName || "",
              scopeId,
              scopeLabel: scopeInfo ? scopeInfo.scopeLabel : "",
              lineStart,
              sourceRange: entry.sourceRange,
              rawStart: segment,
              comment: String(comment || "").trim() || leadingText,
              fields: new Map()
            };
            stack.push({ name, nameUpper });
            continue;
          }

          const prefix = currentNestedPrefix();
          const path = prefix ? `${prefix}-${name}` : name;
          addField(path, {
            lineStart,
            sourceRange: entry.sourceRange,
            raw: segment,
            comment: String(comment || "").trim(),
            typeName: extractStructFieldTypeName(segment)
          });
          stack.push({ name, nameUpper });
          continue;
        }

        if (marker && marker.kind === "END") {
          const name = normalizeIdentifierCandidate(marker.name);
          const nameUpper = name ? name.toUpperCase() : "";

          if (stack.length) {
            const top = stack[stack.length - 1];
            if (top && top.nameUpper && nameUpper && top.nameUpper === nameUpper) {
              stack.pop();
            } else {
              stack.pop();
            }
          }

          if (!stack.length && current) {
            defs.push(current);
            current = null;
          }
          continue;
        }


        if (!stack.length || !current) {
          continue;
        }

        const fieldName = extractStructFieldName(segment);
        if (!fieldName) {
          continue;
        }

        const prefix = currentNestedPrefix();
        const path = prefix ? `${prefix}-${fieldName}` : fieldName;
        addField(path, {
          lineStart,
          sourceRange: entry.sourceRange,
          raw: segment,
          comment: String(comment || "").trim(),
          typeName: extractStructFieldTypeName(segment)
        });
      }
    }

    return defs;
  }

  function resolveStructDefByScope(typeUpper, scopeId, typeStructDefsByScope) {
    if (!typeUpper || !typeStructDefsByScope) {
      return null;
    }

    const scopeMap = typeStructDefsByScope.get(Number(scopeId || 0) || 0);
    return scopeMap && scopeMap.get(typeUpper) || null;
  }

  function resolveStructDefByScopeChain(typeUpper, def, typeStructDefsByScope, context) {
    if (!typeUpper || !def) {
      return null;
    }

    const scopeIds = [Number(def.scopeId || 0) || 0];
    const scopeObject = context && context.idToObject && context.idToObject.get(def.scopeId);
    const classObject = scopeObject && scopeObject.objectType === "CLASS"
      ? scopeObject
      : findAncestor(scopeObject, context.idToObject, "CLASS");
    if (classObject) {
      const classNameUpper = String(getFirstValue(classObject.values, "name") || "").toUpperCase();
      const classDefinition = (context.classBlocks || []).find((candidate) => (
        candidate && candidate.objectType === "CLASS"
        && classifyClassBlock(candidate.raw || "") === "DEFINITION"
        && String(getFirstValue(candidate.values, "name") || "").toUpperCase() === classNameUpper
      ));
      if (classDefinition && classDefinition.id && !scopeIds.includes(classDefinition.id)) {
        scopeIds.push(classDefinition.id);
      }
    }
    if (!scopeIds.includes(0)) {
      scopeIds.push(0);
    }

    for (const scopeId of scopeIds) {
      const resolved = resolveStructDefByScope(typeUpper, scopeId, typeStructDefsByScope);
      if (resolved) {
        return resolved;
      }
      const declarations = context.declByScope && context.declByScope.get(scopeId);
      if (hasNamedTypeDeclaration(declarations, typeUpper)) {
        return null;
      }
    }
    return null;
  }

  function expandNamedStructFields(dataStructDefsByScope, typeStructDefsByScope, context) {
    const expandedByDef = new Map();

    function expand(def, activeTypes) {
      if (!def || !def.nameUpper) {
        return [];
      }

      const key = `${Number(def.scopeId || 0) || 0}:${def.nameUpper}`;
      if (activeTypes.has(key)) {
        return [];
      }
      if (expandedByDef.has(def)) {
        return expandedByDef.get(def);
      }

      const nextActiveTypes = new Set(activeTypes);
      nextActiveTypes.add(key);
      const fieldsByPath = new Map();
      for (const field of def.fields.values()) {
        if (!field || !field.path) {
          continue;
        }
        if (!fieldsByPath.has(field.pathUpper)) {
          fieldsByPath.set(field.pathUpper, field);
        }

        const nestedDef = resolveStructDefByScopeChain(field.typeNameUpper, def, typeStructDefsByScope, context);
        if (!nestedDef) {
          continue;
        }

        for (const nestedField of expand(nestedDef, nextActiveTypes)) {
          const path = `${field.path}-${nestedField.path}`;
          const pathUpper = path.toUpperCase();
          if (!fieldsByPath.has(pathUpper)) {
            fieldsByPath.set(pathUpper, {
              ...nestedField,
              path,
              pathUpper
            });
          }
        }
      }

      const fields = Array.from(fieldsByPath.values());
      expandedByDef.set(def, fields);
      return fields;
    }

    for (const scopeMap of [...dataStructDefsByScope.values(), ...typeStructDefsByScope.values()]) {
      for (const def of scopeMap.values()) {
        const fields = expand(def, new Set());
        def.fields = new Map(fields.map((field) => [field.pathUpper, field]));
      }
    }
  }

  function parseStructMarker(segment) {
    const text = String(segment || "");
    const beginMatch = text.match(/\bBEGIN\s+OF\s+([A-Za-z_][A-Za-z0-9_]*)/i);
    if (beginMatch) {
      return { kind: "BEGIN", name: beginMatch[1] };
    }

    const endMatch = text.match(/\bEND\s+OF\s+([A-Za-z_][A-Za-z0-9_]*)/i);
    if (endMatch) {
      return { kind: "END", name: endMatch[1] };
    }

    return null;
  }

  function extractStructFieldName(segment) {
    const text = String(segment || "").trim();
    if (!text) {
      return "";
    }

    const match = text.match(/^([A-Za-z_][A-Za-z0-9_]*)/);
    if (!match) {
      return "";
    }

    const candidate = match[1] || "";
    const upper = candidate.toUpperCase();
    if (["BEGIN", "END", "INCLUDE"].includes(upper)) {
      return "";
    }

    return normalizeIdentifierCandidate(candidate) || "";
  }

  function extractStructFieldTypeName(segment) {
    const text = String(segment || "");
    const match = text.match(/\b(?:TYPE|LIKE|STRUCTURE)\s+(?!REF\b)([A-Za-z_][A-Za-z0-9_]*)/i);
    return match ? normalizeIdentifierCandidate(match[1]) || "" : "";
  }

  function resolveStructDefByContext(typeUpper, context, typeStructDefsByScope) {
    if (!typeUpper || !typeStructDefsByScope) {
      return null;
    }

    const scopeIds = [];
    for (const scopeId of [context && context.procId, context && context.classDefId]) {
      const normalizedScopeId = Number(scopeId || 0) || 0;
      if (normalizedScopeId && !scopeIds.includes(normalizedScopeId)) {
        scopeIds.push(normalizedScopeId);
      }
    }
    scopeIds.push(0);
    for (const scopeId of scopeIds) {
      const structMap = typeStructDefsByScope.get(scopeId);
      if (structMap && structMap.has(typeUpper)) {
        return structMap.get(typeUpper);
      }

      const declarations = context && context.declByScope && context.declByScope.get(scopeId);
      if (hasNamedTypeDeclaration(declarations, typeUpper)) {
        return null;
      }
    }

    return null;
  }

  function hasNamedTypeDeclaration(declarations, typeUpper) {
    const declaration = declarations && declarations.get(typeUpper);
    return Boolean(declaration && declaration.objectType === "TYPES");
  }

  function getStructTypeCandidateFromDeclObject(obj) {
    if (!obj) {
      return "";
    }

    const type = getFirstValue(obj.values, "type");
    const like = getFirstValue(obj.values, "like");
    const structure = getFirstValue(obj.values, "structure");

    const candidate = type || like || structure;
    const normalized = normalizeIdentifierCandidate(candidate);
    return normalized || "";
  }

  function patchDeclComment(declByScope, scopeId, nameUpper, comment) {
    const trimmed = String(comment || "").trim();
    if (!declByScope || !declByScope.has(scopeId)) {
      return;
    }

    const scopeMap = declByScope.get(scopeId);
    if (!scopeMap || !scopeMap.has(nameUpper)) {
      return;
    }

    const decl = scopeMap.get(nameUpper);
    if (decl && String(decl.comment || "").trim() !== trimmed) {
      decl.comment = trimmed;
    }
  }

  function attachStructFieldDecls({
    allObjects,
    idToObject,
    declByScope,
    scopeInfoById,
    procedureBlocks,
    classBlocks,
    classInfo,
    fileName,
    structDefs
  }) {
    const dataByScope = structDefs && structDefs.dataByScope ? structDefs.dataByScope : new Map();
    const typeByScope = structDefs && structDefs.typeByScope ? structDefs.typeByScope : new Map();

    // 1) DATA inline structs: create `${var}-${field}` decls with per-field comments.
    for (const [scopeId, defsByName] of dataByScope.entries()) {
      const scopeInfo = scopeInfoById.get(scopeId) || buildFallbackScopeInfo(scopeId);

      for (const def of defsByName.values()) {
        if (!def || !def.name || !def.nameUpper) {
          continue;
        }

        patchDeclComment(declByScope, scopeId, def.nameUpper, def.comment || "");

        for (const field of def.fields.values()) {
          const fullName = `${def.name}-${field.path}`;
          addDecl(declByScope, scopeId, fullName, {
            id: null,
            objectType: "STRUCT_FIELD",
            name: fullName,
            file: fileName || "",
            lineStart: field.lineStart || null,
            ...(field.sourceRange && { sourceRange: field.sourceRange }),
            raw: field.raw || "",
            comment: field.comment || "",
            scopeId,
            scopeLabel: scopeInfo.scopeLabel,
            scopeType: scopeInfo.scopeType,
            scopeName: scopeInfo.scopeName,
            structName: def.name,
            fieldPath: field.path,
            structObjectType: def.kind || "DATA",
            structLineStart: def.lineStart || null,
            ...(def.sourceRange && { structSourceRange: def.sourceRange }),
            structRaw: def.rawStart || "",
            structComment: def.comment || ""
          });
        }
      }
    }

    // 2) Typed declarations: `DATA ls_s TYPE ty_s.` -> create `ls_s-field` from `TYPES ... BEGIN OF ty_s`.
    for (const obj of allObjects || []) {
      if (!obj || !obj.objectType || !obj.values) {
        continue;
      }

      const structMeta = obj.extras && typeof obj.extras === "object" ? obj.extras.structDef : null;
      if (structMeta && structMeta.isDecl === false) {
        continue;
      }

      const declName = getFirstValue(obj.values, "name");
      const normalizedDeclName = normalizeIdentifierCandidate(declName);
      if (!normalizedDeclName) {
        continue;
      }

      const scopeId = getDeclarationScopeId(obj, idToObject, procedureBlocks, classBlocks);
      const scopeInfo = scopeInfoById.get(scopeId) || buildFallbackScopeInfo(scopeId);

      // Skip if already an inline DATA struct in the same scope (DATA wins; addDecl also protects).
      const dataScopeMap = dataByScope.get(scopeId);
      if (dataScopeMap && dataScopeMap.has(normalizedDeclName.toUpperCase())) {
        continue;
      }

      const typeName = getStructTypeCandidateFromDeclObject(obj);
      if (!typeName) {
        continue;
      }

      const typeUpper = typeName.toUpperCase();
      const context = buildResolveContext(obj, idToObject, declByScope, classInfo);
      const typeDef = resolveStructDefByContext(typeUpper, context, typeByScope);
      if (!typeDef) {
        continue;
      }

      patchDeclComment(declByScope, typeDef.scopeId || scopeId, typeUpper, typeDef.comment || "");

      for (const field of typeDef.fields.values()) {
        const fullName = `${normalizedDeclName}-${field.path}`;
        addDecl(declByScope, scopeId, fullName, {
          id: null,
          objectType: "STRUCT_FIELD",
          name: fullName,
          file: fileName || "",
          lineStart: field.lineStart || null,
          ...(field.sourceRange && { sourceRange: field.sourceRange }),
          raw: field.raw || "",
          comment: field.comment || "",
          scopeId,
          scopeLabel: scopeInfo.scopeLabel,
          scopeType: scopeInfo.scopeType,
          scopeName: scopeInfo.scopeName,
          structName: normalizedDeclName,
          fieldPath: field.path,
          structObjectType: obj.objectType || "DATA",
          structId: obj.id || null,
          structLineStart: obj.lineStart || null,
          ...(obj.extras?.statementChain && { structSourceRange: obj.extras.statementChain.sourceRange }),
          structRaw: obj.raw || "",
          structComment: obj.comment || "",
          structTypeName: typeDef.name || typeName,
          structTypeLineStart: typeDef.lineStart || null,
          structTypeRaw: typeDef.rawStart || "",
          structTypeComment: typeDef.comment || ""
        });
      }
    }
  }

  function collectAllObjects(roots) {
    const list = [];
    for (const root of roots || []) {
      walkObject(root, list);
    }
    return list;
  }

  function walkObject(node, list) {
    if (!node) {
      return;
    }

    list.push(node);
    if (Array.isArray(node.children)) {
      for (const child of node.children) {
        walkObject(child, list);
      }
    }
  }

  function buildClassInfo(allObjects) {
    const byName = new Map();
    for (const obj of allObjects) {
      if (!obj || obj.objectType !== "CLASS") {
        continue;
      }
      const className = getFirstValue(obj.values, "name");
      if (!className) {
        continue;
      }
      const classNameUpper = className.toUpperCase();
      const kind = classifyClassBlock(obj.raw || "");
      if (!byName.has(classNameUpper)) {
        byName.set(classNameUpper, { definition: null, implementation: null });
      }
      const entry = byName.get(classNameUpper);
      if (kind === "DEFINITION") {
        entry.definition = obj;
      } else if (kind === "IMPLEMENTATION") {
        entry.implementation = obj;
      }
    }

    const methodParamsByClassAndName = new Map();
    for (const [classNameUpper, entry] of byName.entries()) {
      const classDef = entry.definition;
      if (!classDef || !Array.isArray(classDef.children)) {
        continue;
      }

      for (const child of classDef.children) {
        if (!child || !["METHODS", "CLASS-METHODS"].includes(child.objectType)) {
          continue;
        }

        const methodName = getFirstValue(child.values, "name");
        if (!methodName) {
          continue;
        }

        const signature = child.extras && child.extras.methodSignature ? child.extras.methodSignature : null;
        const params = signature && Array.isArray(signature.params) ? signature.params : [];
        const paramsByNameUpper = new Map();

        for (const param of params) {
          if (!param || !param.name) {
            continue;
          }
          paramsByNameUpper.set(param.name.toUpperCase(), {
            id: child.id,
            objectType: "METHOD_PARAM",
            name: param.name,
            file: child.file || "",
            lineStart: child.lineStart || null,
            raw: child.raw || "",
            comment: "",
            scopeId: child.id,
            scopeLabel: `METHODSIG:${classNameUpper}=>${methodName.toUpperCase()}`,
            scopeType: "METHODSIG",
            scopeName: methodName,
            classNameUpper,
            methodNameUpper: methodName.toUpperCase(),
            methodSignatureKey: `${classNameUpper}:${methodName.toUpperCase()}`,
            section: param.section || "",
            typing: param.typing || null
          });
        }

        methodParamsByClassAndName.set(`${classNameUpper}:${methodName.toUpperCase()}`, {
          classNameUpper,
          methodNameUpper: methodName.toUpperCase(),
          paramsByNameUpper,
          signatureId: child.id
        });
      }
    }

    return {
      byName,
      methodParamsByClassAndName
    };
  }

  function classifyClassBlock(raw) {
    const upper = String(raw || "").toUpperCase();
    if (upper.includes(" DEFINITION")) {
      return "DEFINITION";
    }
    if (upper.includes(" IMPLEMENTATION")) {
      return "IMPLEMENTATION";
    }
    return "";
  }

  function getFirstValue(values, name) {
    if (!values) {
      return "";
    }

    if (Array.isArray(values)) {
      for (const entry of values) {
        if (entry && entry.name === name) {
          return entry.value || "";
        }
      }
      return "";
    }

    if (typeof values !== "object") {
      return "";
    }

    const entryOrList = values[name];
    if (!entryOrList) {
      return "";
    }

    const entry = Array.isArray(entryOrList) ? entryOrList[0] : entryOrList;
    return entry && entry.value ? entry.value || "" : "";
  }

  function ensureScopeMap(declByScope, scopeId) {
    if (!declByScope.has(scopeId)) {
      declByScope.set(scopeId, new Map());
    }
  }

  function addDecl(declByScope, scopeId, name, declInfo) {
    const normalized = normalizeIdentifierCandidate(name);
    if (!normalized) {
      return;
    }
    const upper = normalized.toUpperCase();
    ensureScopeMap(declByScope, scopeId);
    const map = declByScope.get(scopeId);
    if (!map.has(upper)) {
      map.set(upper, declInfo);
    }
  }

  function getDeclarationScopeId(obj, idToObject, procedureBlocks, classBlocks) {
    if (!obj) {
      return 0;
    }
    const procId = getProcedureScopeId(obj, idToObject);
    if (procId) {
      return procId;
    }

    const line = obj.lineStart || 0;
    return getStatementScopeId(line, [], classBlocks);
  }

  function getProcedureScopeId(obj, idToObject) {
    let current = obj;
    while (current) {
      if (["FORM", "FUNCTION", "METHOD"].includes(current.objectType)) {
        return current.id || 0;
      }
      current = current.parent ? idToObject.get(current.parent) : null;
    }
    return 0;
  }

  function getStatementScopeId(lineStart, procedureBlocks, classBlocks) {
    const proc = findInnermostBlock(lineStart, procedureBlocks);
    if (proc) {
      return proc.id || 0;
    }
    const cls = findInnermostBlock(lineStart, classBlocks);
    if (cls) {
      return cls.id || 0;
    }
    return 0;
  }

  function findInnermostBlock(line, blocks) {
    let best = null;
    let bestSize = Infinity;
    const currentLine = Number(line || 0);

    for (const block of blocks || []) {
      const start = Number(block.lineStart || 0);
      const end = Number(block.block && block.block.lineEnd ? block.block.lineEnd : 0);
      if (!start || !end) {
        continue;
      }
      if (currentLine < start || currentLine > end) {
        continue;
      }
      const size = end - start;
      if (size < bestSize) {
        best = block;
        bestSize = size;
      }
    }

    return best;
  }

  function getDeclaredNamesFromObject(obj) {
    if (!obj || !obj.objectType) {
      return [];
    }

    const structMeta = obj.extras && typeof obj.extras === "object" ? obj.extras.structDef : null;
    if (structMeta && structMeta.isDecl === false) {
      return [];
    }

    const type = obj.objectType;
    if (["DATA", "CONSTANTS", "PARAMETERS", "SELECT-OPTIONS", "TYPES", "RANGES", "STATICS", "CLASS-DATA", "FIELD-SYMBOLS", "TABLES"].includes(type)) {
      const name = getFirstValue(obj.values, "name");
      return name ? [name] : [];
    }

    return [];
  }

  function buildDeclInfoFromObject(obj, name, scopeInfo) {
    const scope = scopeInfo || buildFallbackScopeInfo(0);
    const referenceType = getFirstValue(obj.values, "refTo");
    return {
      id: obj.id || null,
      objectType: obj.objectType || "",
      name: normalizeIdentifierCandidate(name) || name || "",
      file: obj.file || "",
      lineStart: obj.lineStart || null,
      raw: obj.raw || "",
      ...(obj.extras?.statementChain && { sourceRange: obj.extras.statementChain.sourceRange }),
      comment: obj.comment || "",
      scopeId: scope.scopeId,
      scopeLabel: scope.scopeLabel,
      scopeType: scope.scopeType,
      scopeName: scope.scopeName,
      ...(referenceType ? { typeName: referenceType } : {})
    };
  }

  function buildFallbackScopeInfo(scopeId) {
    const id = Number(scopeId || 0) || 0;
    if (!id) {
      return { scopeId: 0, scopeType: "GLOBAL", scopeLabel: "GLOBAL", scopeName: "" };
    }
    return { scopeId: id, scopeType: "SCOPE", scopeLabel: `SCOPE:${id}`, scopeName: "" };
  }

  function buildScopeInfoById({ idToObject }) {
    const map = new Map();
    map.set(0, buildFallbackScopeInfo(0));

    for (const [id, obj] of idToObject.entries()) {
      if (!obj || !obj.objectType) {
        continue;
      }

      const type = obj.objectType;
      if (!["FORM", "FUNCTION", "METHOD", "CLASS", "METHODS", "CLASS-METHODS"].includes(type)) {
        continue;
      }

      if (type === "FORM") {
        const formName = getFirstValue(obj.values, "name") || "";
        const upper = formName ? formName.toUpperCase() : "";
        map.set(id, {
          scopeId: id,
          scopeType: "FORM",
          scopeLabel: upper ? `FORM:${upper}` : `FORM:${id}`,
          scopeName: formName
        });
        continue;
      }

      if (type === "FUNCTION") {
        const functionName = getFirstValue(obj.values, "name") || "";
        const upper = functionName ? functionName.toUpperCase() : "";
        map.set(id, {
          scopeId: id,
          scopeType: "FUNCTION",
          scopeLabel: upper ? `FUNCTION:${upper}` : `FUNCTION:${id}`,
          scopeName: functionName
        });
        continue;
      }

      if (type === "METHOD") {
        const methodName = getFirstValue(obj.values, "name") || "";
        const methodUpper = methodName ? methodName.toUpperCase() : "";
        const classUpper = findAncestorNameUpper(obj, idToObject, "CLASS");
        const label = classUpper && methodUpper
          ? `METHOD:${classUpper}=>${methodUpper}`
          : methodUpper
              ? `METHOD:${methodUpper}`
              : `METHOD:${id}`;

        map.set(id, {
          scopeId: id,
          scopeType: "METHOD",
          scopeLabel: label,
          scopeName: methodName
        });
        continue;
      }

      if (type === "CLASS") {
        const className = getFirstValue(obj.values, "name") || "";
        const classUpper = className ? className.toUpperCase() : "";
        map.set(id, {
          scopeId: id,
          scopeType: "CLASS",
          scopeLabel: classUpper ? `CLASS:${classUpper}` : `CLASS:${id}`,
          scopeName: className
        });
        continue;
      }

      if (type === "METHODS" || type === "CLASS-METHODS") {
        const methodName = getFirstValue(obj.values, "name") || "";
        const methodUpper = methodName ? methodName.toUpperCase() : "";
        const classUpper = findAncestorNameUpper(obj, idToObject, "CLASS");
        const label = classUpper && methodUpper
          ? `METHODSIG:${classUpper}=>${methodUpper}`
          : methodUpper
              ? `METHODSIG:${methodUpper}`
              : `METHODSIG:${id}`;

        map.set(id, {
          scopeId: id,
          scopeType: "METHODSIG",
          scopeLabel: label,
          scopeName: methodName
        });
      }
    }

    return map;
  }

  function findAncestorNameUpper(obj, idToObject, objectType) {
    let current = obj;
    while (current) {
      if (current.objectType === objectType) {
        const name = getFirstValue(current.values, "name") || "";
        return name ? name.toUpperCase() : "";
      }
      current = current.parent ? idToObject.get(current.parent) : null;
    }
    return "";
  }

  function buildFormsByNameUpper(allObjects) {
    const map = new Map();
    for (const obj of allObjects || []) {
      if (!obj || obj.objectType !== "FORM") {
        continue;
      }

      const name = getFirstValue(obj.values, "name") || (obj.extras && obj.extras.form ? obj.extras.form.name : "");
      if (!name) {
        continue;
      }

      const upper = String(name).toUpperCase();
      if (!map.has(upper)) {
        map.set(upper, obj);
      }
    }
    return map;
  }

  function declIdentityKey(decl) {
    if (!decl) {
      return "";
    }
    const objectType = decl.objectType || "";
    const scopeLabel = decl.scopeLabel || "";
    const name = decl.name || "";
    const file = decl.file || "";
    const line = decl.lineStart || "";
    return `${objectType}|${scopeLabel}|${name}|${file}|${line}`;
  }

  function resolveLocalMethodInfo(callObj, call, { idToObject, declByScope, classInfo }) {
    const target = String(call && call.target || "").trim();
    if (!target || /[()]/.test(target)) return null;
    let classNameUpper = "";
    let methodNameUpper = "";
    const staticMatch = target.match(/^([A-Za-z_\/][A-Za-z0-9_\/]*)\s*=>\s*([A-Za-z_][A-Za-z0-9_]*)$/);
    const instanceMatch = target.match(/^([^\s]+?)\s*->\s*([A-Za-z_][A-Za-z0-9_]*)$/);
    const context = buildResolveContext(callObj, idToObject, declByScope, classInfo);
    if (staticMatch) {
      classNameUpper = staticMatch[1].toUpperCase();
      methodNameUpper = staticMatch[2].toUpperCase();
    } else if (instanceMatch) {
      const receiver = instanceMatch[1].trim();
      methodNameUpper = instanceMatch[2].toUpperCase();
      if (receiver.toUpperCase() === "ME") {
        classNameUpper = context.classNameUpper;
      } else {
        const receiverDecl = resolveDecl(receiver, context);
        const typeName = receiverDecl && (receiverDecl.typeName || (receiverDecl.typing && receiverDecl.typing.value));
        if (typeName) classNameUpper = String(typeName).replace(/^REF\s+TO\s+/i, "").trim().toUpperCase();
      }
    } else if (/^[A-Za-z_][A-Za-z0-9_]*$/.test(target)) {
      classNameUpper = context.classNameUpper;
      methodNameUpper = target.toUpperCase();
    }
    if (!classNameUpper || !methodNameUpper) return null;
    return classInfo.methodParamsByClassAndName.get(`${classNameUpper}:${methodNameUpper}`) || null;
  }

  function buildMethodCallBindings(callObj, call, methodInfo) {
    if (!methodInfo) return [];
    const sectionMap = { IMPORTING: "exporting", EXPORTING: "importing", CHANGING: "changing", RETURNING: "receiving" };
    const result = [];
    for (const param of methodInfo.paramsByNameUpper.values()) {
      const sourceSection = sectionMap[param.section] || "";
      const list = call[sourceSection] || [];
      const implicitReturn = param.section === "RETURNING" && !/^CALL\s+METHOD\b/i.test(callObj.raw)
        && list.length === 1 && list[0].name === "result";
      const actual = implicitReturn ? list[0] : list.find(entry => entry.name.toUpperCase() === param.name.toUpperCase()) || null;
      result.push({
        param,
        actual,
        sourceSection,
        sourceIndex: actual ? list.indexOf(actual) : -1
      });
    }
    const positional = Array.isArray(call.positional) ? call.positional : [];
    if (positional.length === 1 && !call.exporting?.length) {
      const values = splitByCommaOutsideQuotes(String(positional[0].value || ""))
        .map((value) => value.trim()).filter(Boolean);
      const importing = result.filter((entry) => entry.param.section === "IMPORTING" && !entry.actual);
      if (values.length === 1 && importing.length === 1) {
        importing[0].actual = positional[0];
        importing[0].sourceSection = "positional";
        importing[0].sourceIndex = 0;
      }
    }
    return result;
  }

  function attachCallOrigins({ allObjects, idToObject, declByScope, classInfo }) {
    const forms = buildFormsByNameUpper(allObjects);
    const functions = new Map();
    const methodBodies = buildLocalMethodBodies(allObjects, idToObject);
    const states = new Map();
    const bindings = [];
    const context = { idToObject, declByScope, classInfo };
    const paramKinds = new Set(["FORM_PARAM", "METHOD_PARAM", "FUNCTION_PARAM"]);
    for (const obj of allObjects) {
      if (obj.objectType === "FUNCTION") {
        const name = String(obj.extras?.function?.name || "").toUpperCase();
        functions.set(name, functions.has(name) ? null : obj);
      }
    }
    for (const scope of declByScope.values()) {
      for (const decl of scope.values()) {
        if (paramKinds.has(decl.objectType)) states.set(decl, { roots: new Map(), incomplete: false });
      }
    }

    for (const obj of allObjects) {
      const objectType = String(obj && obj.objectType || "").toUpperCase();
      if (objectType === "FUNCTION") {
        const name = String(obj.extras?.function?.name || "").trim().toUpperCase();
        if (name && functions.get(name) === obj) {
          obj.extras.sourceProcedureKey = `FUNCTION:${name}`;
        }
        continue;
      }
      if (objectType !== "METHOD" && objectType !== "METHODS" && objectType !== "CLASS-METHODS") {
        continue;
      }
      const classNameUpper = findAncestorNameUpper(obj, idToObject, "CLASS");
      const methodNameUpper = String(getFirstValue(obj.values, "name") || "").trim().toUpperCase();
      const key = classNameUpper && methodNameUpper ? `${classNameUpper}:${methodNameUpper}` : "";
      if (key && methodBodies.get(key)) {
        if (!obj.extras || typeof obj.extras !== "object") obj.extras = {};
        obj.extras.sourceProcedureKey = `METHOD:${classNameUpper}=>${methodNameUpper}`;
      }
    }

    for (const obj of allObjects) {
      const extras = obj.extras || {};
      if (extras.callMethod) {
        const method = resolveLocalMethodInfo(obj, extras.callMethod, context);
        const methodBindings = buildMethodCallBindings(obj, extras.callMethod, method);
        bindings.push(...methodBindings);
        if (method && methodBodies.get(`${method.classNameUpper}:${method.methodNameUpper}`)) {
          extras.callMethod.sourceProcedureKey = `METHOD:${method.classNameUpper}=>${method.methodNameUpper}`;
          extras.callMethod.sourceBindings = toSourceBindings(methodBindings);
        }
      }
      if (extras.callFunction) {
        const functionObj = resolveLocalFunctionInfo(extras.callFunction, functions);
        if (functionObj) {
          const functionBindings = buildFunctionCallBindings(extras.callFunction, functionObj, declByScope);
          bindings.push(...functionBindings);
          extras.callFunction.sourceProcedureKey = `FUNCTION:${String(functionObj.extras?.function?.name || "").trim().toUpperCase()}`;
          extras.callFunction.sourceBindings = toSourceBindings(functionBindings);
        }
      }
      const call = extras.performCall;
      if (!call || call.program) continue;
      const form = forms.get(String(call.form || "").toUpperCase());
      if (!form) continue;
      for (const section of ["using", "changing", "tables"]) {
        const params = form.extras.form.params.filter(param => param.section === section.toUpperCase());
        for (const [index, param] of params.entries()) {
          bindings.push({ param: declByScope.get(form.id)?.get(param.name.toUpperCase()), actual: call[section]?.[index] });
        }
      }
    }

    function visitOrigins(decl, accept) {
      if (!decl) return false;
      const fieldOfParam = decl.objectType === "STRUCT_FIELD" && paramKinds.has(decl.structObjectType);
      if (!fieldOfParam && !paramKinds.has(decl.objectType)) {
        accept(decl);
        return true;
      }
      const baseName = fieldOfParam ? decl.structName : decl.name;
      const formal = declByScope.get(decl.scopeId)?.get(baseName.toUpperCase());
      const state = states.get(formal);
      if (!state) return false;
      let complete = !state.incomplete;
      for (const root of state.roots.values()) {
        const origin = fieldOfParam ? projectPerformOriginField(root, decl, declByScope) : root;
        if (origin) accept(origin);
        else complete = false;
      }
      return complete;
    }

    // A parameter can acquire only roots from the source catalog. Complete the
    // sets before treating an empty set as an unresolved caller (including cycles).
    function propagate() {
      let changed;
      do {
        changed = false;
        for (const { param, actual } of bindings) {
          const state = states.get(param);
          if (!state) continue;
          const actualValue = String(actual && actual.value || "").trim();
          const actualBase = actualValue.replace(/\s*\[\s*\]\s*$/, "");
          const simple = actual && (normalizeIdentifierCandidate(actualBase) ||
            /^(?:DATA|FINAL)\(\w+\)$/i.test(actualValue));
          const complete = simple && visitOrigins(actual.valueDecl, origin => {
            const key = declIdentityKey(origin);
            if (!state.roots.has(key)) {
              state.roots.set(key, origin);
              changed = true;
            }
          });
          if (!complete && !state.incomplete) {
            state.incomplete = true;
            changed = true;
          }
        }
      } while (changed);
    }
    propagate();
    let unresolved = false;
    for (const state of states.values()) {
      if (!state.roots.size && !state.incomplete) {
        state.incomplete = true;
        unresolved = true;
      }
    }
    if (unresolved) propagate();

    const localActuals = new Set(bindings.map(binding => binding.actual).filter(Boolean));
    function annotate(target, decl) {
      const roots = [];
      const complete = visitOrigins(decl, root => roots.push(root));
      target.originDecls = roots;
      if (!complete && (roots.length || localActuals.has(target))) target.originIncomplete = true;
    }
    for (const scope of declByScope.values()) {
      for (const decl of scope.values()) {
        const type = decl.objectType === "STRUCT_FIELD" ? decl.structObjectType : decl.objectType;
        if (type === "METHOD_PARAM" || type === "FUNCTION_PARAM") annotate(decl, decl);
      }
    }
    for (const obj of allObjects) {
      const extras = obj.extras || {};
      const signature = extras.form || extras.function || extras.methodSignature;
      for (const param of signature?.params || []) {
        annotate(param, declByScope.get(obj.id)?.get(param.name.toUpperCase()));
      }
      const call = extras.performCall || extras.callFunction || extras.callMethod;
      if (!call) continue;
      for (const section of ["using", "changing", "tables", "exporting", "importing", "receiving", "exceptions", "positional"]) {
        for (const entry of call[section] || []) {
          if (section !== "positional" || entry.valueDecl) annotate(entry, entry.valueDecl);
        }
      }
    }
  }

  function buildLocalMethodBodies(allObjects, idToObject) {
    const bodies = new Map();
    for (const obj of allObjects || []) {
      if (!obj || obj.objectType !== "METHOD") continue;
      const classBlock = findAncestor(obj, idToObject, "CLASS");
      if (!classBlock || classifyClassBlock(classBlock.raw || "") !== "IMPLEMENTATION") continue;
      const classNameUpper = String(getFirstValue(classBlock.values, "name") || "").trim().toUpperCase();
      const methodNameUpper = String(getFirstValue(obj.values, "name") || "").trim().toUpperCase();
      if (!classNameUpper || !methodNameUpper) continue;
      const key = `${classNameUpper}:${methodNameUpper}`;
      bodies.set(key, bodies.has(key) ? null : obj);
    }
    return bodies;
  }

  function toSourceBindings(bindings) {
    return (bindings || []).map(({ param, sourceSection, sourceIndex }) => ({
      paramName: param && param.name ? param.name : "",
      section: sourceSection || "",
      index: Number.isInteger(sourceIndex) ? sourceIndex : -1
    })).filter((binding) => binding.paramName && binding.section);
  }

  function buildFunctionCallBindings(call, functionObj, declByScope) {
    if (!functionObj || !functionObj.extras || !functionObj.extras.function) {
      return [];
    }

    const declMap = declByScope && declByScope.get(functionObj.id);
    if (!declMap) {
      return [];
    }
    const bindings = [];
    const mappings = [
      ["exporting", "IMPORTING"],
      ["importing", "EXPORTING"],
      ["changing", "CHANGING"],
      ["tables", "TABLES"]
    ];
    for (const [callSection, formalSection] of mappings) {
      const actuals = Array.isArray(call && call[callSection]) ? call[callSection] : [];
      const formals = functionObj.extras.function.params
        .filter((param) => param && param.section === formalSection);
      for (let index = 0; index < formals.length; index += 1) {
        const param = formals[index];
        const formalDecl = declMap.get(String(param.name || "").toUpperCase()) || null;
        if (!formalDecl) {
          continue;
        }
        const actual = actuals.find((entry) => entry
          && String(entry.name || "").toUpperCase() === String(param.name || "").toUpperCase()) || null;
        bindings.push({
          param: formalDecl,
          actual,
          sourceSection: callSection,
          sourceIndex: actual ? actuals.indexOf(actual) : -1
        });
      }
    }
    return bindings;
  }

  function resolveLocalFunctionInfo(call, functionsByNameUpper) {
    const rawName = String(call && call.name || "").trim();
    if (!/^['`][^'`]+['`]$/.test(rawName)) return null;
    if (String(call && call.destination || "").trim()
      || call.inBackgroundTask
      || call.inUpdateTask
      || call.startingNewTask
      || call.asSeparateUnit
      || String(call && call.task || "").trim()) {
      return null;
    }
    const name = rawName.replace(/^['`]|['`]$/g, "").toUpperCase();
    return functionsByNameUpper instanceof Map ? functionsByNameUpper.get(name) || null : null;
  }


  function projectPerformOriginField(baseDecl, valueDecl, declByScope) {
    if (!baseDecl || !valueDecl) {
      return null;
    }

    const localFieldPath = String(valueDecl.fieldPath || "").trim();
    if (!localFieldPath) {
      return null;
    }

    const baseName = String(baseDecl.name || "").trim();
    const scopeId = Number(baseDecl.scopeId || 0) || 0;
    const canonical = declByScope && declByScope.get(scopeId)
      && declByScope.get(scopeId).get(`${baseName}-${localFieldPath}`.toUpperCase());
    if (canonical && canonical.objectType === "STRUCT_FIELD") {
      return canonical;
    }
    return null;
  }

  function extractInlineDeclarations(raw) {
    const text = String(raw || "");

    const results = [];

    [
      /@?DATA\s*\(\s*([^)]+)\s*\)/gi,
      /@?FINAL\s*\(\s*([^)]+)\s*\)/gi,
      /FIELD-SYMBOL\s*\(\s*(<[^>]+>)\s*\)/gi
    ].forEach((regex) => {
      let match = null;
      while ((match = regex.exec(text))) {
        const candidate = normalizeIdentifierCandidate(match[1]);
        if (candidate) {
          results.push(candidate);
        }
      }
    });

    return Array.from(new Set(results));
  }

  function normalizeIdentifierCandidate(raw) {
    let trimmed = String(raw || "").trim();
    if (!trimmed) {
      return "";
    }
    // ABAP SQL host escape: @lv_x / @lt_rows-field
    if (trimmed.startsWith("@")) {
      trimmed = trimmed.slice(1).trim();
    }
    if (!trimmed) {
      return "";
    }
    if (/^<[^>]+>$/.test(trimmed)) {
      return trimmed;
    }
    if (/^SY-[A-Za-z_][A-Za-z0-9_]*$/i.test(trimmed)) {
      return trimmed.toUpperCase();
    }
    if (/^(<[^>]+>|[A-Za-z_][A-Za-z0-9_]*)(-[A-Za-z_][A-Za-z0-9_]*)+$/i.test(trimmed)) {
      return trimmed;
    }
    if (/^[A-Za-z_][A-Za-z0-9_]*$/.test(trimmed)) {
      return trimmed;
    }
    return "";
  }

  function buildResolveContext(obj, idToObject, declByScope, classInfo) {
    const procId = getProcedureScopeId(obj, idToObject);
    const methodBlock = findAncestor(obj, idToObject, "METHOD");
    const classBlock = findAncestor(obj, idToObject, "CLASS");

    const classNameUpper = classBlock ? getFirstValue(classBlock.values, "name").toUpperCase() : "";
    const methodNameUpper = methodBlock ? getFirstValue(methodBlock.values, "name").toUpperCase() : "";
    const classDef = classNameUpper && classInfo.byName.get(classNameUpper)
      ? classInfo.byName.get(classNameUpper).definition
      : null;

    const methodParamsEntry = classNameUpper && methodNameUpper
      ? classInfo.methodParamsByClassAndName.get(`${classNameUpper}:${methodNameUpper}`)
      : null;

    return {
      obj,
      procId,
      classNameUpper,
      methodNameUpper,
      classDefId: classDef ? classDef.id : 0,
      declByScope,
      methodParamsByNameUpper: methodParamsEntry ? methodParamsEntry.paramsByNameUpper : null
    };
  }

  function findAncestor(obj, idToObject, objectType) {
    let current = obj;
    while (current) {
      if (current.objectType === objectType) {
        return current;
      }
      current = current.parent ? idToObject.get(current.parent) : null;
    }
    return null;
  }

  function annotateValuesWithDecls(values, context) {
    const annotateEntry = (entry) => {
      if (!entry || !entry.value) {
        return;
      }
      const objectType = String(context && context.obj && context.obj.objectType || "").toUpperCase();
      const entryName = String(entry.name || "").trim().toLowerCase();
      if (["ASSERT", "CHECK", "WHILE"].includes(objectType) && entryName === "condition") {
        return;
      }
      if (objectType === "MESSAGE") {
        const mode = String(context.obj.extras && context.obj.extras.message && context.obj.extras.message.mode || "");
        if (entryName === "raising" || entryName === "withraw" || (["shorthand", "reference"].includes(mode) && ["message", "id", "messagetype", "number"].includes(entryName))) {
          return;
        }
      }
      if (objectType === "WRITE" && ["position", "formatraw"].includes(entryName)) {
        return;
      }
      if (objectType === "CONCATENATE" && entryName === "sourcesraw") {
        return;
      }
      const ref = extractFirstIdentifierFromExpression(entry.value);
      const decl = ref ? resolveDecl(ref, context) : null;
      if (decl) {
        entry.declRef = ref;
        entry.decl = decl;
      }

      // Keep the legacy primary binding above, but expose every resolvable
      // identifier in compound expressions for additive Template editing.
      const isCompoundEntry = (objectType === "ASSIGNMENT" && entryName === "expr")
        || (objectType === "WRITE" && entryName === "output")
        || (["MOVE", "MOVE-CORRESPONDING"].includes(objectType) && entryName === "source")
        || Boolean(context.obj.extras && context.obj.extras.stringProcessing && entry.keywordText);
      if (isCompoundEntry) annotateExpressionDecls(entry, context);
    };

    if (Array.isArray(values)) {
      for (const entry of values) {
        annotateEntry(entry);
      }
      return;
    }

    if (!values || typeof values !== "object") {
      return;
    }

    for (const key of Object.keys(values)) {
      const entryOrList = values[key];
      if (Array.isArray(entryOrList)) {
        for (const entry of entryOrList) {
          annotateEntry(entry);
        }
        continue;
      }
      annotateEntry(entryOrList);
    }
  }

  function annotateExpressionDecls(entry, context) {
    const { refs, decls } = collectResolvedExpressionDecls(entry && entry.value, context);
    if (!entry.decl && decls.length) {
      entry.declRef = refs[0];
      entry.decl = decls[0];
    }
    if (decls.length > 1 || (!entry.decl && decls.length)) {
      entry.decls = decls;
      entry.declRefs = refs;
    }
  }

  function collectResolvedExpressionDecls(expression, context, resolveFallback, options) {
    const refs = [];
    const decls = [];
    const seenDecls = new Set();
    for (const candidateRef of extractIdentifierCandidatesFromExpression(expression, options)) {
      const candidateDecl = resolveDecl(candidateRef, context)
        || (typeof resolveFallback === "function" ? resolveFallback(candidateRef) : null);
      if (!candidateDecl) continue;
      const key = `${String(candidateDecl.scopeId ?? "")}:${String(candidateDecl.objectType || "")}:${String(candidateDecl.name || candidateRef).toUpperCase()}`;
      if (seenDecls.has(key)) continue;
      seenDecls.add(key);
      decls.push(candidateDecl);
      refs.push(candidateRef);
    }
    return { refs, decls };
  }

  function annotateResolvedExpressionEntry(entry, context) {
    if (!entry || !entry.value) return;
    const bindings = collectResolvedExpressionDecls(entry.value, context);
    let ref = extractFirstIdentifierFromExpression(entry.value);
    let decl = ref ? resolveDecl(ref, context) : null;
    if (!ref && bindings.refs.length) {
      ref = bindings.refs[0];
      decl = bindings.decls[0] || null;
    }
    if (ref) entry.valueRef = ref;
    if (decl) entry.valueDecl = decl;
    if (bindings.decls.length > 1 || (!decl && bindings.decls.length)) {
      entry.decls = bindings.decls;
      entry.declRefs = bindings.refs;
    }
  }

  function annotateExtrasWithDecls(extras, context) {
    if (!extras || typeof extras !== "object") {
      return;
    }

    if (extras.callFunction) {
      annotateNamedCallExtras(extras.callFunction, context);
    }

    if (extras.callMethod) {
      annotateNamedCallExtras(extras.callMethod, context);
    }

    if (extras.performCall) {
      annotatePerformCallExtras(extras.performCall, context);
    }

    if (extras.submit) {
      annotateSubmitExtras(extras.submit, context);
    }

    if (extras.ifCondition) {
      annotateIfConditionExtras(extras.ifCondition, context);
    }

    if (extras.select) {
      annotateSelectExtras(extras.select, context);
    }

    if (extras.when) {
      annotateWhenExtras(extras.when, context);
    }

    if (extras.readTable) {
      annotateReadTableExtras(extras.readTable, context);
    }

    if (extras.loopAtItab) {
      annotateLoopAtItabExtras(extras.loopAtItab, context);
    }

    if (extras.modifyItab) {
      annotateModifyItabExtras(extras.modifyItab, context);
    }

    if (extras.deleteItab) {
      annotateDeleteItabExtras(extras.deleteItab, context);
    }

    if (extras.message) {
      annotateMessageExtras(extras.message, context);
    }

    if (extras.write) {
      annotateWriteExtras(extras.write, context);
    }

    if (extras.concatenate) {
      annotateConcatenateExtras(extras.concatenate, context);
    }

    if (extras.stringProcessing) {
      annotateStringProcessingValues(context.obj.values, context);
    }
  }

  function annotateScalarDataOperand(container, key, context) {
    if (!container || typeof container !== "object") {
      return;
    }
    const ref = extractFirstIdentifierFromExpression(container[key]);
    if (!ref) {
      return;
    }
    container[`${key}Ref`] = ref;
    const decl = resolveDecl(ref, context);
    if (decl) {
      container[`${key}Decl`] = decl;
    }
  }

  function annotateMessageExtras(message, context) {
    if (!message || typeof message !== "object") {
      return;
    }
    if (!["shorthand", "reference"].includes(String(message.mode || ""))) {
      for (const key of ["message", "id", "messageType", "number"]) {
        annotateScalarDataOperand(message, key, context);
      }
    }
    for (const key of ["displayLike", "into"]) {
      annotateScalarDataOperand(message, key, context);
    }
    const withValues = Array.isArray(message.with) ? message.with : [];
    for (const entry of withValues) {
      if (!entry || typeof entry !== "object") {
        continue;
      }
      const ref = extractFirstIdentifierFromExpression(entry.value);
      if (!ref) {
        continue;
      }
      entry.valueRef = ref;
      const decl = resolveDecl(ref, context);
      if (decl) {
        entry.valueDecl = decl;
      }
    }
  }

  function annotateWriteExtras(write, context) {
    if (!write || typeof write !== "object") {
      return;
    }
    for (const key of ["output", "destination"]) {
      annotateScalarDataOperand(write, key, context);
    }
    const position = write.position && typeof write.position === "object" ? write.position : null;
    if (position) {
      annotateScalarDataOperand(position, "column", context);
      annotateScalarDataOperand(position, "length", context);
    }
    const format = Array.isArray(write.format) ? write.format : [];
    for (const entry of format) {
      if (!entry || typeof entry !== "object") {
        continue;
      }
      const ref = extractFirstIdentifierFromExpression(entry.value);
      if (!ref) {
        continue;
      }
      entry.valueRef = ref;
      const decl = resolveDecl(ref, context);
      if (decl) {
        entry.valueDecl = decl;
      }
    }
  }

  function annotateConcatenateExtras(concatenate, context) {
    if (!concatenate || typeof concatenate !== "object") {
      return;
    }
    for (const key of ["target", "separator", "linesOf"]) {
      annotateScalarDataOperand(concatenate, key, context);
    }
    for (const entry of Array.isArray(concatenate.sources) ? concatenate.sources : []) {
      if (!entry || typeof entry !== "object") {
        continue;
      }
      const ref = extractFirstIdentifierFromExpression(entry.value);
      if (!ref) {
        continue;
      }
      entry.valueRef = ref;
      const decl = resolveDecl(ref, context);
      if (decl) {
        entry.valueDecl = decl;
      }
    }
  }

  function annotateStringProcessingValues(values, context) {
    for (const entry of Object.values(values || {}).flat()) {
      if (!entry || !entry.keywordText) continue;
      let value = String(entry.value || "").trim();
      if (entry.name === "deleting") {
        value = value.replace(/^(?:LEADING|TRAILING)\b\s*/i, "");
      }
      const ref = extractFirstIdentifierFromExpression(value);
      if (!ref) continue;
      entry.valueRef = ref;
      entry.declRef = ref;
      entry.decl = resolveDecl(ref, context);
      entry.valueDecl = entry.decl;
      annotateExpressionDecls(entry, context);
    }
  }

  function annotateNamedCallExtras(call, context) {
    for (const section of ["exporting", "importing", "changing", "receiving", "tables", "exceptions", "positional"]) {
      for (const entry of call[section] || []) {
        const bindings = collectResolvedExpressionDecls(entry.value, context, (candidateRef) => (
          buildPerformFormParamFieldDecl(candidateRef, context)
        ), { includeCallIdentifiers: true });
        let ref = extractFirstIdentifierFromExpression(entry.value);
        let decl = ref && (resolveDecl(ref, context) || buildPerformFormParamFieldDecl(ref, context));
        if (!ref && bindings.refs.length) {
          ref = bindings.refs[0];
          decl = bindings.decls[0] || null;
        }
        if (ref && (decl || section !== "positional")) {
          entry.valueRef = ref;
          entry.valueDecl = decl;
        }
        if (section === "exporting" || section === "positional") {
          if (bindings.decls.length > 1 || (!decl && bindings.decls.length)) {
            entry.decls = bindings.decls;
            entry.declRefs = bindings.refs;
          }
        }
      }
    }
  }

  function annotatePerformCallExtras(performCall, context) {
    for (const sectionName of ["using", "changing", "tables"]) {
      const list = performCall && Array.isArray(performCall[sectionName]) ? performCall[sectionName] : [];
      for (const entry of list) {
        if (!entry || !entry.value) {
          continue;
        }
        const bindings = collectResolvedExpressionDecls(entry.value, context, (candidateRef) => (
          buildPerformFormParamFieldDecl(candidateRef, context)
        ));
        let ref = extractFirstIdentifierFromExpression(entry.value);
        let decl = ref
          ? (resolveDecl(ref, context) || buildPerformFormParamFieldDecl(ref, context))
          : null;
        if (!decl && bindings.decls.length) {
          ref = bindings.refs[0];
          decl = bindings.decls[0];
        }
        if (!ref && !bindings.decls.length) {
          continue;
        }
        entry.valueRef = ref;
        entry.valueDecl = decl;
        if (bindings.decls.length > 1 || (!decl && bindings.decls.length)) {
          entry.decls = bindings.decls;
          entry.declRefs = bindings.refs;
        }
      }
    }

  }

  function buildPerformFormParamFieldDecl(identifier, context) {
    const fieldRef = normalizeIdentifierCandidate(identifier);
    const separator = fieldRef.indexOf("-");
    if (separator <= 0) {
      return null;
    }

    const baseName = fieldRef.slice(0, separator);
    const fieldPath = fieldRef.slice(separator + 1);
    if (!baseName || !fieldPath) {
      return null;
    }

    const baseDecl = resolveDecl(baseName, context);
    if (!baseDecl || String(baseDecl.objectType || "").toUpperCase() !== "FORM_PARAM") {
      return null;
    }

    return {
      id: null,
      objectType: "STRUCT_FIELD",
      name: `${baseDecl.name}-${fieldPath}`,
      file: baseDecl.file || "",
      lineStart: baseDecl.lineStart || null,
      raw: baseDecl.raw || "",
      comment: "",
      scopeId: baseDecl.scopeId || 0,
      scopeLabel: baseDecl.scopeLabel || "",
      scopeType: baseDecl.scopeType || "",
      scopeName: baseDecl.scopeName || "",
      structId: baseDecl.id || null,
      structName: baseDecl.name,
      structObjectType: "FORM_PARAM",
      structLineStart: baseDecl.lineStart || null,
      structRaw: baseDecl.raw || "",
      structComment: baseDecl.comment || "",
      fieldPath,
      synthetic: true,
      sourceUnknown: true
    };
  }

  function annotateSubmitExtras(submit, context) {
    const annotate = (entry, refSource) => {
      if (!entry || !entry.value) return;
      const ref = refSource || extractFirstIdentifierFromExpression(entry.value);
      if (!ref) return;
      entry.valueRef = ref;
      entry.valueDecl = resolveDecl(ref, context);
    };
    for (const name of ["selectionSet", "freeSelections", "selectionTable", "lineSize", "lineCount", "destination", "spoolParameters", "archiveParameters", "job", "jobNumber"]) {
      annotate(submit[name]);
    }
    for (const entry of Array.isArray(submit.with) ? submit.with : []) {
      const match = String(entry.value || "").match(/(?:=|\b(?:IN|EQ|NE|BT|CP|NP|GT|LT|GE|LE)\b)\s+(.+)$/i);
      annotate(entry, match ? extractFirstIdentifierFromExpression(match[1]) : "");
    }
  }

  function annotateIfConditionExtras(ifCondition, context) {
    if (!ifCondition || typeof ifCondition !== "object") {
      return;
    }
    annotateConditionClausesWithDecls(ifCondition.conditions, context);
  }

  function annotateSelectExtras(selectExtras, context) {
    if (!selectExtras || typeof selectExtras !== "object") {
      return;
    }
    annotateConditionClausesWithDecls(selectExtras.whereConditions, context);
    annotateConditionClausesWithDecls(selectExtras.havingConditions, context);
    for (const entry of Array.isArray(selectExtras.intoTargets) ? selectExtras.intoTargets : []) {
      annotateResolvedExpressionEntry(entry, context);
    }
  }

  function annotateWhenExtras(whenExtras, context) {
    for (const entry of Array.isArray(whenExtras && whenExtras.alternatives) ? whenExtras.alternatives : []) {
      annotateResolvedExpressionEntry(entry, context);
    }
  }

  function annotateConditionClausesWithDecls(conditions, context) {
    const list = Array.isArray(conditions) ? conditions : [];
    for (const clause of list) {
      if (!clause || typeof clause !== "object") {
        continue;
      }

      const operatorUpper = String(clause.comparisonOperator || "").toUpperCase();
      const skipRightAnnotation = (operatorUpper === "IS" || operatorUpper === "IS NOT") && isUnaryIsPredicate(clause.rightOperand);
      annotateConditionOperandDecl(clause, "leftOperand", context);
      if (skipRightAnnotation) {
        clause.rightOperandDecl = buildUnaryIsPredicateDeclInfo(clause.rightOperand);
      } else {
        annotateConditionOperandDecl(clause, "rightOperand", context);
      }

      const hasRangeBounds = String(clause.comparisonOperator || "").toUpperCase() === "BETWEEN"
        || String(clause.comparisonOperator || "").toUpperCase() === "NOT BETWEEN"
        || String(clause.comparisonOperator || "").toUpperCase() === "BT"
        || String(clause.comparisonOperator || "").toUpperCase() === "NB";
      if (hasRangeBounds && String(clause.lowerOperand || "").trim() && String(clause.upperOperand || "").trim()) {
        annotateConditionOperandDecl(clause, "lowerOperand", context);
        annotateConditionOperandDecl(clause, "upperOperand", context);
      }
    }
  }

  function annotateConditionOperandDecl(clause, operandKey, context) {
    const operand = String(clause && clause[operandKey] || "").trim();
    if (!operand) return;
    const refKey = `${operandKey}Ref`;
    const declKey = `${operandKey}Decl`;
    const refs = extractIdentifierCandidatesFromExpression(operand);
    const firstRef = refs[0] || "";
    const firstDecl = firstRef ? resolveDecl(firstRef, context) : null;
    const bindings = collectResolvedExpressionDecls(operand, context);
    const primaryRef = firstDecl ? firstRef : (bindings.refs[0] || firstRef);
    const primaryDecl = firstDecl || bindings.decls[0] || buildSyntheticConditionOperandDeclInfo(operand, firstRef);
    if (primaryRef) clause[refKey] = primaryRef;
    clause[declKey] = primaryDecl;
    if (bindings.decls.length > 1) {
      clause[`${operandKey}Decls`] = bindings.decls;
      clause[`${operandKey}Refs`] = bindings.refs;
    }
  }

  function isUnaryIsPredicate(value) {
    const text = String(value || "").trim();
    if (!text) {
      return false;
    }
    return /^(?:NOT\s+)?(?:INITIAL|ASSIGNED|BOUND|SUPPLIED|REQUESTED)$/i.test(text);
  }

  function buildUnaryIsPredicateDeclInfo(value) {
    const text = String(value || "").trim().toUpperCase().replace(/\s+/g, " ");
    if (!text) {
      return null;
    }
    return {
      id: null,
      objectType: "SYSTEM",
      name: text,
      file: "",
      lineStart: null,
      raw: "",
      comment: "",
      scopeId: 0,
      scopeLabel: "SYSTEM",
      scopeType: "SYSTEM",
      scopeName: ""
    };
  }

  function buildSyntheticConditionOperandDeclInfo(rawValue, preferredName) {
    const rawText = String(rawValue || "").trim();
    const preferredText = String(preferredName || "").trim();
    const name = preferredText || rawText;
    if (!name) {
      return null;
    }
    return {
      id: null,
      objectType: "CONDITION_VALUE",
      name,
      file: "",
      lineStart: null,
      raw: rawText,
      comment: "",
      scopeId: 0,
      scopeLabel: "CONDITION",
      scopeType: "SYSTEM",
      scopeName: ""
    };
  }

  function annotateReadTableExtras(readTable, context) {
    if (!readTable || typeof readTable !== "object") {
      return;
    }
    annotateConditionClausesWithDecls(readTable.conditions, context);
    annotateConditionClausesWithDecls(readTable.whereConditions, context);
  }

  function annotateLoopAtItabExtras(loopAtItab, context) {
    if (!loopAtItab || typeof loopAtItab !== "object") {
      return;
    }
    annotateConditionClausesWithDecls(loopAtItab.conditions, context);
  }

  function annotateModifyItabExtras(modifyItab, context) {
    if (!modifyItab || typeof modifyItab !== "object") {
      return;
    }
    annotateConditionClausesWithDecls(modifyItab.conditions, context);
  }

  function annotateDeleteItabExtras(deleteItab, context) {
    if (!deleteItab || typeof deleteItab !== "object") {
      return;
    }
    annotateConditionClausesWithDecls(deleteItab.conditions, context);
  }

  function resolveDecl(identifier, context) {
    const normalized = normalizeIdentifierCandidate(identifier);
    if (!normalized) {
      return null;
    }
    const upper = normalized.toUpperCase();

    const separator = upper.indexOf("-");
    const base = separator > 0 ? upper.slice(0, separator) : "";
    for (const declarations of [
      context.procId && context.declByScope.get(context.procId),
      context.methodParamsByNameUpper,
      context.classDefId && context.declByScope.get(context.classDefId),
      context.declByScope.get(0)
    ]) {
      if (!declarations) continue;
      if (declarations.has(upper)) return declarations.get(upper);
      // The nearest declaration owns every component of its structure.
      if (base && declarations.has(base)) {
        const baseDecl = declarations.get(base);
        if (baseDecl && ["METHOD_PARAM", "FUNCTION_PARAM"].includes(baseDecl.objectType)) {
          const scopeMap = context.declByScope && context.declByScope.get(baseDecl.scopeId);
          const field = scopeMap && scopeMap.get(upper);
          if (field) return field;
          const synthetic = buildMethodParamFieldDecl(baseDecl, normalized.slice(separator + 1));
          if (scopeMap && synthetic) scopeMap.set(upper, synthetic);
          return synthetic;
        }
        return null;
      }
    }
    return buildSystemDeclInfo(normalized);
  }

  function buildMethodParamFieldDecl(baseDecl, fieldPath) {
    const path = normalizeIdentifierCandidate(fieldPath);
    if (!baseDecl || !path) return null;
    return {
      ...baseDecl,
      id: null,
      objectType: "STRUCT_FIELD",
      name: `${baseDecl.name}-${path}`,
      structId: baseDecl.id || null,
      structName: baseDecl.name,
      structObjectType: baseDecl.objectType,
      structLineStart: baseDecl.lineStart || null,
      structRaw: baseDecl.raw || "",
      structComment: baseDecl.comment || "",
      fieldPath: path,
      methodSignatureKey: baseDecl.methodSignatureKey,
      synthetic: true,
      sourceUnknown: true
    };
  }

  function buildSystemDeclInfo(identifier) {
    const upper = String(identifier || "").trim().toUpperCase();
    if (!upper) {
      return null;
    }

    const known = new Set([
      "ABAP_TRUE",
      "ABAP_FALSE",
      "ABAP_UNDEFINED",
      "SPACE",
      "SY-SUBRC",
      "SY-TABIX",
      "SY-UNAME",
      "SY-REPID"
    ]);

    if (!upper.startsWith("SY-") && !known.has(upper)) {
      return null;
    }

    return {
      id: null,
      objectType: "SYSTEM",

      name: upper,
      file: "",
      lineStart: null,
      raw: "",
      comment: "",
      scopeId: 0,
      scopeLabel: "SYSTEM",
      scopeType: "SYSTEM",
      scopeName: ""
    };
  }

  function extractFirstIdentifierFromExpression(expression) {
    let text = String(expression || "").trim();
    if (!text) {
      return "";
    }
    if (text.startsWith("'") || text.startsWith("`")) {
      return "";
    }
    if (/^[+-]?\d/.test(text)) {
      return "";
    }

    // Host escape must be stripped before field-path so @itab-field stays one path.
    if (text.startsWith("@")) {
      text = text.slice(1).trim();
      if (!text) {
        return "";
      }
    }

    const sysMatch = text.match(/^SY-[A-Za-z_][A-Za-z0-9_]*/i);
    if (sysMatch) {
      return sysMatch[0].toUpperCase();
    }

    // Inline decls before field-path: FIELD-SYMBOL(<fs>) looks like path FIELD-SYMBOL.
    const inline = extractFirstInlineDeclaration(text);
    if (inline) {
      return inline;
    }

    const templateRefs = extractIdentifierCandidatesFromExpression(text);
    if (templateRefs.length) {
      return templateRefs[0];
    }
    if (text.startsWith("|")) {
      return "";
    }

    const fieldPath = extractFirstFieldPathFromExpression(text);
    if (fieldPath) {
      return fieldPath;
    }

    const matches = text.matchAll(/<[^>]+>|[A-Za-z_][A-Za-z0-9_]*/g);
    for (const match of matches) {
      const candidate = normalizeIdentifierCandidate(match[0]);
      if (candidate) {
        return candidate;
      }
    }

    return "";
  }

  const EXPRESSION_RESERVED_WORDS = new Set([
    "AND", "OR", "NOT", "IS", "INITIAL", "ASSIGNED", "BOUND", "SUPPLIED", "REQUESTED",
    "EQ", "NE", "LT", "GT", "LE", "GE", "CO", "CN", "CA", "NA", "CS", "NS", "CP", "NP",
    "IN", "BETWEEN", "BT", "NB", "LIKE", "EQUIV", "DIV", "MOD",
    "WHEN", "THEN", "ELSE", "END", "COND", "SWITCH", "CASE", "DEFAULT", "LET", "INTO", "FROM",
    "VALUE", "CONV", "EXACT", "NEW", "REF", "REDUCE", "FOR", "NEXT", "BASE", "THEN",
    "DATA", "FINAL", "FIELD-SYMBOL", "FIELD-SYMBOLS", "TABLE", "LINE", "OF", "TYPE", "LIKE",
    "CASTING", "TO", "USING", "KEY", "COMPONENTS", "WHERE", "HAVING", "GROUP", "BY",
    "EXPORTING", "IMPORTING", "CHANGING", "RECEIVING", "EXCEPTIONS", "OPTIONAL", "DEFAULT",
    "TRUE", "FALSE", "NULL", "ABAP_BOOL", "CONDITION", "VALUE", "TYPE", "SUBKEY", "FIELDS"
  ]);

  function isExpressionReservedToken(tokens, index) {
    const token = tokens[index];
    const upper = String(token && token.upper || "").toUpperCase();
    if (!EXPRESSION_RESERVED_WORDS.has(upper)) return false;
    if (upper === "CONDITION") return false;
    if (upper === "VALUE") {
      const next = tokens[index + 1];
      const afterNext = tokens[index + 2];
      return next && (next.raw === "#" || next.raw === "(" || (next.kind === "identifier" && afterNext && afterNext.raw === "("));
    }
    if (upper === "TYPE") {
      return tokens[index + 1] && tokens[index + 1].upper === "OF";
    }
    return true;
  }

  // Odd levels are template text, even levels are embedded ABAP expressions.
  function scanAbapStringTemplate(source, start = 0) {
    const expressions = [];
    let level = 1;
    let expressionStart = 0;
    let quote = "";
    for (let i = start + 1; i < source.length; i++) {
      const ch = source[i];
      if (level % 2) {
        if (ch === "\\") i++;
        else if (ch === "{") {
          if (level === 1) expressionStart = i + 1;
          level++;
        } else if (ch === "|") {
          if (source[i + 1] === "|") i++;
          else if (--level === 0) return { end: i + 1, closed: true, expressions };
        }
      } else if (quote) {
        if (ch === quote && source[i + 1] === quote) i++;
        else if (ch === quote) quote = "";
      } else if (ch === "'" || ch === "`") quote = ch;
      else if (ch === "|") level++;
      else if (ch === "}") {
        if (--level === 1) expressions.push({ start: expressionStart, end: i });
      }
    }
    return { end: source.length, closed: false, expressions };
  }

  function extractIdentifierCandidatesFromExpression(expression) {
    const tokens = lexAbapSource(String(expression || "")).tokens;
    const candidates = [];
    const seen = new Set();
    for (let index = 0; index < tokens.length; index += 1) {
      const token = tokens[index];
      if (!token) {
        continue;
      }
      if (token.kind === "template") {
        for (const range of scanAbapStringTemplate(token.raw).expressions) {
          const templateExpression = token.raw.slice(range.start, range.end);
          for (const candidate of extractIdentifierCandidatesFromExpression(templateExpression)) {
            const key = String(candidate || "").toUpperCase();
            if (candidate && !seen.has(key)) {
              seen.add(key);
              candidates.push(candidate);
            }
          }
        }
        continue;
      }
      if (token.kind !== "identifier") continue;
      const previous = tokens[index - 1] && tokens[index - 1].raw;
      const next = tokens[index + 1] && tokens[index + 1].raw;
      const previousPrevious = tokens[index - 2] && tokens[index - 2].raw;
      if (["->", "=>", "~"].includes(previous)
        || (previous === ">" && String(previousPrevious || "").endsWith("-"))) {
        continue;
      }
      // In ABAP a substring length is enclosed without spaces: text(len) or text+off(len).
      const lengthToken = tokens[index + 2];
      const closingParen = tokens[index + 3];
      const hasSubstringLength = next === "(" && token.offsetEnd === tokens[index + 1].offsetStart
        && lengthToken && tokens[index + 1].offsetEnd === lengthToken.offsetStart
        && (["identifier", "number"].includes(lengthToken.kind) || lengthToken.raw === "*")
        && closingParen?.raw === ")" && lengthToken.offsetEnd === closingParen.offsetStart;
      if (next === "(" && !hasSubstringLength) {
        continue;
      }
      if (next === "=" && ["(", ",", ":"].includes(previous)) {
        continue;
      }
      // WRITE's WIDTH option is an identifier-shaped format keyword. Reserve
      // it only in option position so a DATA field named `width` remains a
      // real expression candidate on either side of the option.
      if (token.upper === "WIDTH" && next === "=") {
        continue;
      }
      const candidate = normalizeIdentifierCandidate(token.raw);
      const key = String(candidate || "").toUpperCase();
      if (!candidate || isExpressionReservedToken(tokens, index) || seen.has(key)) {
        continue;
      }
      seen.add(key);
      candidates.push(candidate);
    }
    return candidates;
  }

  function extractFirstFieldPathFromExpression(text) {
    const match = String(text || "").match(/^(<[^>]+>|[A-Za-z_][A-Za-z0-9_]*)(?:-[A-Za-z_][A-Za-z0-9_]*)+/);
    if (!match) {
      return "";
    }
    const candidate = normalizeIdentifierCandidate(match[0]);
    return candidate || "";
  }

  function extractFirstInlineDeclaration(text) {
    const patterns = [
      { regex: /@?DATA\s*\(\s*([^)]+)\s*\)/i, group: 1 },
      { regex: /@?FINAL\s*\(\s*([^)]+)\s*\)/i, group: 1 },
      { regex: /FIELD-SYMBOL\s*\(\s*(<[^>]+>)\s*\)/i, group: 1 }
    ];

    let best = null;
    for (const pattern of patterns) {
      const match = pattern.regex.exec(text);
      if (!match) {
        continue;
      }
      const candidate = normalizeIdentifierCandidate(match[pattern.group]);
      if (!candidate) {
        continue;
      }
      if (!best || match.index < best.index) {
        best = { index: match.index, name: candidate };
      }
    }

    return best ? best.name : "";
  }

  const CONDITION_OPERATORS = new Set([
    "=",
    "<>",
    "<",
    ">",
    "<=",
    ">=",
    "EQ",
    "NE",
    "LT",
    "GT",
    "LE",
    "GE",
    "CO",
    "CN",
    "CA",
    "NA",
    "CS",
    "NS",
    "CP",
    "NP",
    "IN",
    "NOT",
    "BETWEEN",
    "IS",
    "BT",
    "NB"
  ]);

  const CONDITION_CONNECTORS = new Set(["AND", "OR"]);

  function isConditionOperator(tokenUpper) {
    return CONDITION_OPERATORS.has(String(tokenUpper || "").toUpperCase());
  }

  function isConditionConnector(tokenUpper) {
    return CONDITION_CONNECTORS.has(String(tokenUpper || "").toUpperCase());
  }

  function normalizeReadTableKeyConditionSource(segmentRaw) {
    const raw = String(segmentRaw || "").trim();
    if (!raw) {
      return "";
    }

    const match = raw.match(/^(?:[A-Za-z_][A-Za-z0-9_]*\s+)?COMPONENTS\s+(.+)$/i);
    if (!match) {
      return raw;
    }
    return String(match[1] || "").trim();
  }

  function parseConditionClauses(segmentRaw, options) {
    const raw = String(segmentRaw || "").trim();
    if (!raw) {
      return [];
    }

    const allowImplicitAnd = !options || options.allowImplicitAnd !== false;
    const tokens = tokenize(`${raw}.`);
    if (!tokens.length) {
      return [];
    }

    const clauses = [];
    let index = 0;

    while (index < tokens.length) {
      while (index < tokens.length && isConditionConnector(tokens[index].upper)) {
        index += 1;
      }
      if (index >= tokens.length) {
        break;
      }

      let opIndex = -1;
      for (let i = index; i < tokens.length; i += 1) {
        if (isConditionConnector(tokens[i].upper)) {
          break;
        }
        const candidateUpper = String(tokens[i].upper || "").toUpperCase();
        const isNotBetweenStart = candidateUpper === "NOT"
          && String(tokens[i + 1] && tokens[i + 1].upper || "").toUpperCase() === "BETWEEN";
        if (isConditionOperator(candidateUpper) && (candidateUpper !== "NOT" || isNotBetweenStart)) {
          opIndex = i;
          break;
        }
      }
      if (opIndex <= index) {
        break;
      }

      const leftTokens = tokens.slice(index, opIndex);
      if (!leftTokens.length) {
        index = opIndex + 1;
        continue;
      }

      const operatorToken = String(tokens[opIndex].upper || "").toUpperCase();
      const isIsNotOperator = operatorToken === "IS"
        && String(tokens[opIndex + 1] && tokens[opIndex + 1].upper || "").toUpperCase() === "NOT";
      const isNotBetweenOperator = operatorToken === "NOT"
        && String(tokens[opIndex + 1] && tokens[opIndex + 1].upper || "").toUpperCase() === "BETWEEN";
      const operatorEnd = isIsNotOperator || isNotBetweenOperator ? opIndex + 1 : opIndex;
      const rightStart = operatorEnd + 1;
      if (rightStart >= tokens.length) {
        break;
      }

      let rightEnd = tokens.length - 1;
      let explicitConnectorIndex = -1;
      let implicitNextClauseIndex = -1;
      const operatorUpper = isIsNotOperator
        ? "IS NOT"
        : isNotBetweenOperator
          ? "NOT BETWEEN"
          : operatorToken;
      const expectsRangeBounds = ["BT", "NB", "BETWEEN", "NOT BETWEEN"].includes(operatorUpper);
      let rangeConnectorConsumed = false;

      for (let i = rightStart; i < tokens.length; i += 1) {
        if (isConditionConnector(tokens[i].upper)) {
          if (expectsRangeBounds && !rangeConnectorConsumed && String(tokens[i].upper || "").toUpperCase() === "AND") {
            rangeConnectorConsumed = true;
            continue;
          }
          explicitConnectorIndex = i;
          rightEnd = i - 1;
          break;
        }

        const next = tokens[i + 1];
        if (allowImplicitAnd && i > rightStart && next && isConditionOperator(next.upper)) {
          implicitNextClauseIndex = i;
          rightEnd = i - 1;
          break;
        }
      }

      const rightTokens = tokens.slice(rightStart, rightEnd + 1);
      if (!rightTokens.length) {
        if (explicitConnectorIndex >= 0) {
          index = explicitConnectorIndex + 1;
          continue;
        }
        break;
      }

      const leftOperand = leftTokens.map((token) => token.raw).join(" ").trim();
      const rightOperand = rightTokens.map((token) => token.raw).join(" ").trim();
      const comparisonOperator = tokens
        .slice(opIndex, operatorEnd + 1)
        .map((token) => token.raw)
        .join(" ")
        .trim();
      if (!leftOperand || !rightOperand || !comparisonOperator) {
        break;
      }

      let logicalConnector = "";
      if (explicitConnectorIndex >= 0) {
        logicalConnector = String(tokens[explicitConnectorIndex].upper || "").trim();
      } else if (implicitNextClauseIndex >= 0) {
        logicalConnector = "AND";
      }

      const clause = {
        leftOperand,
        rightOperand,
        comparisonOperator,
        logicalConnector
      };
      if (expectsRangeBounds) {
        const rangeAndIndex = rightTokens.findIndex((token) => String(token.upper || "").toUpperCase() === "AND");
        if (rangeAndIndex > 0 && rangeAndIndex < rightTokens.length - 1) {
          clause.lowerOperand = rightTokens.slice(0, rangeAndIndex).map((token) => token.raw).join(" ").trim();
          clause.upperOperand = rightTokens.slice(rangeAndIndex + 1).map((token) => token.raw).join(" ").trim();
        }
      }
      clauses.push(clause);

      if (explicitConnectorIndex >= 0) {
        index = explicitConnectorIndex + 1;
      } else if (implicitNextClauseIndex >= 0) {
        index = implicitNextClauseIndex;
      } else {
        break;
      }
    }

    return clauses;
  }

  function parseArgumentTokens(segmentRaw) {
    const trimmed = String(segmentRaw || "").trim();
    if (!trimmed) {
      return [];
    }

    const tokens = tokenize(`${trimmed}.`);
    return tokens.map((token) => token.raw).filter(Boolean);
  }

  function parsePerformArgumentTokens(segmentRaw) {
    const trimmed = String(segmentRaw || "").trim();
    if (!trimmed) {
      return [];
    }

    const tokens = lexAbapSource(trimmed).tokens.filter((token) => token.kind !== "comment");
    const argumentsList = [];
    let groupStart = -1;
    let nesting = 0;
    for (let index = 0; index < tokens.length; index += 1) {
      const token = tokens[index];
      const previous = tokens[index - 1];
      const separated = previous && previous.offsetEnd < token.offsetStart;
      if (groupStart >= 0 && separated && nesting === 0) {
        argumentsList.push(trimmed.slice(groupStart, previous.offsetEnd).trim());
        groupStart = -1;
      }
      if (groupStart < 0) groupStart = token.offsetStart;
      if (["(", "[", "{"].includes(token.raw)) nesting++;
      else if ([")", "]", "}"].includes(token.raw)) nesting = Math.max(0, nesting - 1);
    }
    if (groupStart >= 0 && tokens.length) {
      argumentsList.push(trimmed.slice(groupStart, tokens.at(-1).offsetEnd).trim());
    }
    return argumentsList;
  }

  function parseAssignments(segmentRaw) {
    const trimmed = String(segmentRaw || "").trim();
    if (!trimmed) {
      return [];
    }

    const tokens = lexAbapSource(trimmed).tokens;
    const assignments = [];
    let depth = 0;
    let valueStart = 0;
    for (let index = 0; index < tokens.length; index += 1) {
      const token = tokens[index];
      if (depth === 0 && token.kind === "identifier" && tokens[index + 1]?.raw === "=") {
        if (assignments.length) assignments.at(-1).value = trimmed.slice(valueStart, token.offsetStart).trim();
        assignments.push({ name: token.raw, value: "" });
        valueStart = tokens[++index].offsetEnd;
      } else if (["(", "[", "{"].includes(token.raw)) {
        depth += 1;
      } else if ([")", "]", "}"].includes(token.raw)) {
        depth = Math.max(0, depth - 1);
      }
    }
    if (assignments.length) assignments.at(-1).value = trimmed.slice(valueStart).trim();
    return assignments;
  }

  function valuesToFirstValueMap(values) {
    const map = {};

    if (Array.isArray(values)) {
      for (const entry of values) {
        if (!entry || !entry.name) {
          continue;
        }
        if (map[entry.name] === undefined) {
          map[entry.name] = entry.value || "";
        }
      }
      return map;
    }

    if (!values || typeof values !== "object") {
      return map;
    }

    for (const [name, entryOrList] of Object.entries(values)) {
      const entry = Array.isArray(entryOrList) ? entryOrList[0] : entryOrList;
      if (!entry) {
        continue;
      }
      map[name] = entry.value || "";
    }

    return map;
  }

  function groupEntriesByKey(entries, key) {
    const map = {};
    for (const entry of entries || []) {
      if (!entry || entry[key] === undefined || entry[key] === null) {
        continue;
      }

      const name = String(entry[key]).trim();
      if (!name) {
        continue;
      }

      const current = map[name];
      if (current === undefined) {
        map[name] = entry;
        continue;
      }

      if (Array.isArray(current)) {
        current.push(entry);
        continue;
      }


      map[name] = [current, entry];
    }
    return map;
  }

  function parseFormSignature(valueMap) {
    const usingParams = parseFormParamDefs("USING", valueMap.usingRaw || "");
    const changingParams = parseFormParamDefs("CHANGING", valueMap.changingRaw || "");
    const tablesParams = parseFormParamDefs("TABLES", valueMap.tablesRaw || "");
    const exceptions = parseFormExceptions(valueMap.raisingRaw || "");

    const params = [...usingParams, ...changingParams, ...tablesParams];
    const namesUpper = new Set(params.map((param) => param.name.toUpperCase()));

    return {
      params,
      exceptions,
      namesUpper
    };
  }

  function parseFunctionInterfaceComment(commentLines) {
    const params = [];
    const exceptions = [];
    let section = "";
    let hasLocalInterface = false;

    for (const rawLine of commentLines || []) {
      const lineInfo = rawLine && typeof rawLine === "object"
        ? rawLine
        : { text: rawLine, line: null, raw: rawLine };
      const text = String(lineInfo.text || "")
        .replace(/^[*"]+/, "")
        .trim();
      if (!text) {
        continue;
      }
      if (/LOCAL\s+INTERFACE\s*:/i.test(text)) {
        hasLocalInterface = true;
        continue;
      }

      const sectionMatch = text.match(/^(IMPORTING|EXPORTING|CHANGING|TABLES|EXCEPTIONS)\s*:?$/i);
      if (sectionMatch) {
        section = sectionMatch[1].toUpperCase();
        continue;
      }
      if (!section) {
        continue;
      }

      if (section === "EXCEPTIONS") {
        const exception = text.match(/^([A-Za-z_][A-Za-z0-9_-]*)(?:\s+(.*))?$/);
        if (exception) {
          exceptions.push({ name: exception[1], value: String(exception[2] || "").trim() });
        }
        continue;
      }

      const param = text.match(/^(?:VALUE\(([^)]+)\)|REFERENCE\(([^)]+)\)|([A-Za-z_][A-Za-z0-9_]*))\s*(.*)$/i);
      if (!param) {
        continue;
      }
      const name = String(param[1] || param[2] || param[3] || "").trim();
      if (!name) {
        continue;
      }
      const trailing = String(param[4] || "").trim();
      const tokens = trailing ? tokenize(`${trailing}.`) : [];
      const typingIndex = tokens.findIndex((token) => ["TYPE", "LIKE", "STRUCTURE"].includes(token.upper));
      const typing = typingIndex >= 0 ? readTyping(tokens, typingIndex) : null;
      params.push({
        section,
        name,
        typing,
        lineStart: Number(lineInfo.line || 0) || null,
        raw: String(lineInfo.raw || lineInfo.text || ""),
        doc: null
      });
    }

    return { params, exceptions, hasLocalInterface };
  }

  function parseFormParamDefs(section, segmentRaw) {
    const trimmed = String(segmentRaw || "").trim();
    if (!trimmed) {
      return [];
    }

    const tokens = tokenize(`${trimmed}.`);
    const params = [];
    const seen = new Set();

    for (let index = 0; index < tokens.length; index += 1) {
      const tokenUpper = tokens[index].upper;
      if (!["TYPE", "LIKE", "STRUCTURE"].includes(tokenUpper)) {
        continue;
      }

      const nameToken = tokens[index - 1];
      if (!nameToken) {
        continue;
      }

      const name = normalizeFormParamName(nameToken.raw);
      if (!name) {
        continue;
      }

      const key = `${section}:${name.toUpperCase()}`;
      if (seen.has(key)) {
        continue;
      }

      const typing = readTyping(tokens, index);
      params.push({
        section,
        name,
        typing
      });

      seen.add(key);
    }

    if (params.length) {
      return params;
    }

    for (const token of tokens) {
      const name = normalizeFormParamName(token.raw);
      if (!name) {
        continue;
      }
      const key = `${section}:${name.toUpperCase()}`;
      if (seen.has(key)) {
        continue;
      }
      params.push({
        section,
        name,
        typing: null
      });
      seen.add(key);
    }

    return params;
  }

  function readTyping(tokens, keywordIndex) {
    const kind = tokens[keywordIndex].upper;
    const next = tokens[keywordIndex + 1];
    const next2 = tokens[keywordIndex + 2];
    const next3 = tokens[keywordIndex + 3];

    if ((kind === "TYPE" || kind === "LIKE") && next && next.upper === "REF" && next2 && next2.upper === "TO" && next3) {
      return { kind: `${kind} REF TO`, value: next3.raw };
    }

    if (next) {
      return { kind, value: next.raw };
    }

    return { kind, value: "" };
  }

  function parseFormExceptions(segmentRaw) {
    const trimmed = String(segmentRaw || "").trim();
    if (!trimmed) {
      return [];
    }

    const tokens = tokenize(`${trimmed}.`);
    return tokens
      .map((token) => token.raw)
      .filter(Boolean)
      .map((name) => ({ name }));
  }

  function normalizeFormParamName(raw) {
    const trimmed = String(raw || "").trim();
    if (!trimmed) {
      return "";
    }

    const valueMatch = trimmed.match(/^VALUE\(([^)]+)\)$/i);
    const candidate = valueMatch ? valueMatch[1] : trimmed;
    const cleaned = candidate.replace(/^[([{]+/, "").replace(/[)\]}]+$/, "").trim();

    if (!/^[A-Za-z_][A-Za-z0-9_]*$/.test(cleaned)) {
      return "";
    }

    return cleaned;
  }

  function parseFormDocComment(commentLines) {
    const params = [];
    let formName = "";

    for (const line of commentLines || []) {
      const text = String(line || "").trim();
      if (!text) {
        continue;
      }

      if (!formName) {
        const match = text.match(/\bForm\s+([A-Za-z_][A-Za-z0-9_]*)\b/i);
        if (match) {
          formName = match[1];
        }
      }

      const paramMatch = text.match(/^(-->|<--|<->)\s+([A-Za-z_][A-Za-z0-9_]*)\s*(.*)$/);
      if (!paramMatch) {
        continue;
      }

      const direction = decodeArrowDirection(paramMatch[1]);
      const name = paramMatch[2];
      const desc = String(paramMatch[3] || "").trim();

      params.push({
        direction,
        name,
        text: desc
      });
    }

    return {
      formName,
      params
    };
  }

  function decodeArrowDirection(symbol) {
    if (symbol === "-->") {
      return "in";
    }
    if (symbol === "<--") {
      return "out";
    }
    return "inout";
  }

  // Tokens keep literal and template punctuation opaque. A chain delimiter ends
  // a complete logical statement, even if the common prefix opened a parenthesis.
  function getStatementChainParts(tokens) {
    const colonIndex = tokens.findIndex(token => token.raw === ":");
    if (colonIndex < 1 || (tokens[0].upper === "EXEC" && tokens[1]?.upper === "SQL")) return null;
    const colon = tokens[colonIndex];
    const parts = [];
    let prefixDepth = 0;
    const nesting = raw => ["(", "[", "{"].includes(raw) ? 1 : [")", "]", "}"].includes(raw) ? -1 : 0;
    for (const token of tokens.slice(0, colonIndex)) prefixDepth += nesting(token.raw);
    let depth = prefixDepth;
    let first = null;
    let last = null;
    for (const token of tokens.slice(colonIndex + 1)) {
      if (token.kind === "comment" || token.raw === ":") continue;
      if (token.kind === "period" || (token.raw === "," && depth === 0)) {
        if (first) parts.push({ first, last, delimiter: token });
        first = last = null;
        depth = prefixDepth;
        continue;
      }
      depth += nesting(token.raw);
      if (!first) first = token;
      last = token;
    }
    if (first) parts.push({ first, last, delimiter: null });
    return parts.length ? { colon, parts } : null;
  }

  function expandStatementChain(statement, configs) {
    if (!statement.raw.includes(":") || /^EXEC\s+SQL\b/i.test(statement.raw)) return [statement];
    const entries = statement.lineEntries;
    const text = entries.map(entry => entry.code || "").join("\n");
    const tokens = lexAbapSource(text).tokens;
    const chain = getStatementChainParts(tokens);
    if (!chain) return [statement];
    let prefix = text.slice(0, chain.colon.offsetStart).trim().replace(/\s*\n\s*/g, " ");
    if (configs.some(config => config.match?.startKeyword === prefix.toUpperCase())) prefix = prefix.toUpperCase();
    // SAP treats additional colons after the shared prefix as whitespace.
    const physical = text.split("");
    for (const token of tokens) {
      if (token.raw === ":" && token.offsetStart > chain.colon.offsetStart) physical[token.offsetStart] = " ";
    }
    const body = physical.join("");
    const items = chain.parts.map(({ first, last, delimiter }, index) => {
      const start = entries[first.lineStart - 1];
      const end = entries[(delimiter || last).lineStart - 1];
      const prev = entries[first.lineStart - 2];
      const prior = entries[first.lineStart - 3];
      const previousDelimiter = index ? chain.parts[index - 1].delimiter : chain.colon;
      const leading = previousDelimiter?.lineStart < first.lineStart && prev?.isCommentOnly && prev.line === start.line - 1
        && !(prior?.isCommentOnly && prior.line === prev.line - 1)
        ? prev.commentOnlyText : "";
      const inline = delimiter && !end.code.slice(delimiter.columnEnd - 1).trim() ? end.comment : "";
      const comment = inline || leading || "";
      const suffix = body.slice(first.offsetStart, last.offsetEnd).replace(/\s*\n\s*/g, " ");
      const raw = prefix + " " + suffix + ".";
      const lastEntry = entries[last.lineEnd - 1];
      const sourceRange = {
        lineStart: start.line,
        columnStart: start.columnStart + first.columnStart - 1,
        lineEnd: lastEntry.line,
        columnEnd: lastEntry.columnStart + last.columnEnd - 1
      };
      return { raw, lineStart: start.line, segmentIndex: statement.segmentIndex,
        comment, commentLines: comment ? [comment] : [], leadingComments: [],
        lineEntries: [{ line: start.line, code: raw, comment }],
        statementChain: { index: index + 1, prefixLine: statement.lineStart, sourceRange } };
    });
    // Structured declarations need the whole list to track nested BEGIN/END OF.
    if (/^(?:DATA|TYPES|STATICS|CONSTANTS|CLASS-DATA)$/i.test(prefix)
      && items.some(item => /^(?:DATA|TYPES|STATICS|CONSTANTS|CLASS-DATA)\s+BEGIN\s+OF\b/i.test(item.raw))) {
      statement.declarationChain = items;
      return [statement];
    }
    return items;
  }

  function splitByCommaOutsideQuotes(text) {
    const parts = [];
    let current = "";
    let inSingleQuote = false;
    let inBacktick = false;
    let inPipe = false;
    let parenDepth = 0;
    let bracketDepth = 0;
    let braceDepth = 0;

    for (let index = 0; index < text.length; index += 1) {
      const char = text[index];
      const next = index + 1 < text.length ? text[index + 1] : "";

      if (char === "'" && !inBacktick && !inPipe) {
        if (inSingleQuote && next === "'") {
          current += "''";
          index += 1;
          continue;
        }
        inSingleQuote = !inSingleQuote;
        current += char;
        continue;
      }

      if (char === "`" && !inSingleQuote && !inPipe) {
        if (inBacktick && next === "`") {
          current += "``";
          index += 1;
          continue;
        }
        inBacktick = !inBacktick;
        current += char;
        continue;
      }

      if (char === "|" && !inSingleQuote && !inBacktick) {
        if (inPipe && next === "|") {
          current += "||";
          index += 1;
          continue;
        }
        inPipe = !inPipe;
        current += char;
        continue;
      }

      if (!inSingleQuote && !inBacktick && !inPipe) {
        if (char === "(") parenDepth += 1;
        else if (char === ")") parenDepth = Math.max(0, parenDepth - 1);
        else if (char === "[") bracketDepth += 1;
        else if (char === "]") bracketDepth = Math.max(0, bracketDepth - 1);
        else if (char === "{") braceDepth += 1;
        else if (char === "}") braceDepth = Math.max(0, braceDepth - 1);
      }

      if (char === "," && !inSingleQuote && !inBacktick && !inPipe
        && parenDepth === 0 && bracketDepth === 0 && braceDepth === 0) {
        parts.push(current.trim());
        current = "";
        continue;
      }

      current += char;
    }

    if (current.trim()) {
      parts.push(current.trim());
    }

    return parts;
  }

  function escapeRegExp(text) {
    return String(text).replace(/[.*+?^${}()|[\]\\]/g, "\\$&");
  }

  function tokenize(statementRaw) {
    const trimmed = statementRaw.trim();
    if (!trimmed) {
      return [];
    }

    const withoutDot = trimmed.replace(/\.$/, "").trim();
    const tokens = [];
    let index = 0;

    while (index < withoutDot.length) {
      const char = withoutDot[index];

      if (/\s/.test(char)) {
        index += 1;
        continue;
      }

      if (char === "|") {
        const end = scanAbapStringTemplate(withoutDot, index).end;
        tokens.push(withoutDot.slice(index, end));
        index = end;
        continue;
      }
      if (char === "'" || char === "`") {
        const quoteChar = char;
        let end = index + 1;
        while (end < withoutDot.length) {
          const current = withoutDot[end];
          const next = end + 1 < withoutDot.length ? withoutDot[end + 1] : "";
          if (current === quoteChar) {
            if (next === quoteChar) {
              end += 2;
              continue;
            }
            end += 1;
            break;
          }
          end += 1;
        }
        const token = withoutDot.slice(index, end);
        tokens.push(token);
        index = end;
        continue;
      }

      let end = index + 1;
      while (end < withoutDot.length && !/\s/.test(withoutDot[end])) {
        end += 1;
      }
      const token = withoutDot.slice(index, end);
      tokens.push(token);
      index = end;
    }

    return tokens
      .map((token) => token.replace(/[,:\u00A0]+$/, ""))
      .filter(Boolean)
      .map((token) => ({
        raw: token,
        upper: token.toUpperCase()
      }));
  }

  function detectKeywords(tokens, config) {
    const keywords = [];
    const phraseEntries = buildPhraseEntries(config.keywordPhrases);

    for (let i = 0; i < tokens.length; i += 1) {
      const match = matchPhraseAt(tokens, i, phraseEntries);
      if (match) {
        const phraseText = tokens
          .slice(i, i + match.length)
          .map((token) => token.raw)
          .join(" ");

        keywords.push({ text: phraseText, label: match.label });
        if (config.statementHeadOnly) break;
        i += match.length - 1;
        continue;
      }

      const label = config.keywordLabels[tokens[i].upper];
      if (label) {
        keywords.push({ text: tokens[i].raw, label });
      }
    }

    return keywords;
  }

  function buildPhraseEntries(phraseMap) {
    return Object.entries(phraseMap || {})
      .map(([phrase, label]) => ({
        phrase,
        label,
        tokens: phrase.split(/\s+/)
      }))
      .sort((a, b) => b.tokens.length - a.tokens.length);
  }

  function matchPhraseAt(tokens, index, phraseEntries) {
    for (const entry of phraseEntries) {
      if (index + entry.tokens.length > tokens.length) {
        continue;
      }

      let matches = true;
      for (let offset = 0; offset < entry.tokens.length; offset += 1) {
        if (tokens[index + offset].upper !== entry.tokens[offset]) {
          matches = false;
          break;
        }
      }

      if (matches) {
        return {
          phrase: entry.phrase,
          label: entry.label,
          length: entry.tokens.length
        };
      }
    }

    return null;
  }

  function captureValues(tokens, config, commentText, raw) {
    const values = [];
    const descMap = config.valueDescriptions || {};
    const rules = (config.captureRules || []).filter(
      (rule) => rule.afterTokens && rule.afterTokens.length
    );
    const statementDesc = commentText || "";

    for (let index = 0; index < tokens.length; index += 1) {
      let bestRule = null;

      for (const rule of rules) {
        if (!matchesTokens(tokens, index, rule.afterTokens)) {
          continue;
        }

        if (!bestRule || rule.afterTokens.length > bestRule.afterTokens.length) {
          bestRule = rule;
        }
      }

      if (!bestRule) {
        continue;
      }

      const valueIndex = index + bestRule.afterTokens.length;
      if (valueIndex < tokens.length) {
        const captured = captureValue(tokens, valueIndex, bestRule, raw);
        // Empty rest captures must not win first-slot (e.g. SELECT SINGLE FROM … FIELDS …).
        if (bestRule.capture !== "next" && !String(captured.raw || "").trim()) {
          index += bestRule.afterTokens.length - 1;
          continue;
        }
        const userDesc = resolveUserDesc(descMap, bestRule.descKey, captured.upper);
        const isDeclaration = declarationCommentObjects.has(String(config.object || "").toUpperCase());
        const codeDesc = isDeclaration && bestRule.name === "name" ? statementDesc : "";

        values.push({
          name: bestRule.name,
          value: captured.raw,
          label: bestRule.label || bestRule.name,
          userDesc: userDesc || "",
          codeDesc
        });
      }

      index += bestRule.afterTokens.length - 1;
      if (config.statementHeadOnly) break;
    }

    return values;
  }

  function captureAssignmentValues(tokens, raw) {
    if (tokens[0]?.raw.includes("[") || tokens[1]?.raw === "[") {
      const operator = findTableAssignmentOperator(getAssignmentLexicalTokens(raw));
      if (operator) return [
        makeCustomValueEntry("target", raw.slice(0, operator.offsetStart).trim(), "target"),
        makeCustomValueEntry("op", operator.raw, "op"),
        makeCustomValueEntry("expr", raw.slice(operator.offsetEnd).replace(/\.\s*$/, "").trim(), "expr")
      ];
    }
    let assignmentTokens = tokens;
    if (Array.isArray(tokens) && tokens.length < 3) {
      assignmentTokens = getAssignmentLexicalTokens(raw);
    }
    if (!Array.isArray(assignmentTokens) || assignmentTokens.length < 3) {
      return [];
    }

    const target = assignmentTokens[0] ? assignmentTokens[0].raw : "";
    const op = assignmentTokens[1] ? assignmentTokens[1].raw : "";
    const expr = assignmentTokens
      .slice(2)
      .map((t) => t.raw)
      .join(" ")
      .trim();

    return [
      { name: "target", value: target, label: "target", userDesc: "", codeDesc: "" },
      { name: "op", value: op, label: "op", userDesc: "", codeDesc: "" },
      { name: "expr", value: expr, label: "expr", userDesc: "", codeDesc: "" }
    ];
  }

  function captureMethodCallExpressionValues(raw) {
    const parsed = parseMethodCallExpressionFromRaw(raw);
    if (!parsed) {
      return [];
    }

    const values = [];
    const addEntry = (name, value, label) => {
      const text = String(value || "").trim();
      if (!text) {
        return;
      }
      values.push({
        name,
        value: text,
        label: label || name,
        userDesc: "",
        codeDesc: ""
      });
    };

    addEntry("target", parsed.callTarget, "target");

    if (parsed.receivingTarget && !parsed.sectionRawByName.receivingRaw) {
      addEntry("receivingRaw", `result = ${parsed.receivingTarget}`, "receiving");
    }

    for (const sectionName of ["exporting", "importing", "changing", "receiving", "exceptions"]) {
      const rawKey = `${sectionName}Raw`;
      addEntry(rawKey, parsed.sectionRawByName[rawKey], sectionName);
    }

    return values;
  }

  function parseMethodCallExpressionFromRaw(raw) {
    const textRaw = String(raw || "").trim();
    if (!textRaw) {
      return null;
    }

    const text = textRaw.endsWith(".")
      ? textRaw.slice(0, -1).trim()
      : textRaw;

    if (!text || /^CALL\s+METHOD\b/i.test(text)) {
      return null;
    }

    let receivingTarget = "";
    let callExpr = text;

    const assignmentMatch = text.match(
      /^(<[^>]+>|[A-Za-z_][A-Za-z0-9_]*(?:-[A-Za-z_][A-Za-z0-9_]*)*)\s*=(?!>)\s*(.+)$/i
    );
    if (assignmentMatch) {
      receivingTarget = assignmentMatch[1].trim();
      callExpr = assignmentMatch[2].trim();
    }

    const staticCallMatch = ABAP_STATIC_METHOD_CALL_PATTERN.exec(callExpr);
    if (staticCallMatch) {
      const argsRaw = staticCallMatch[2].trim();
      return {
        receivingTarget,
        callExpr,
        callTarget: staticCallMatch[1],
        argsRaw,
        sectionRawByName: parseMethodCallExpressionSectionRaw(argsRaw)
      };
    }

    const constructorCallMatch = ABAP_CONSTRUCTOR_METHOD_CALL_PATTERN.exec(callExpr);
    if (constructorCallMatch) {
      const argsRaw = constructorCallMatch[2].trim();
      return {
        receivingTarget,
        callExpr,
        callTarget: constructorCallMatch[1].trim(),
        argsRaw,
        sectionRawByName: parseMethodCallExpressionSectionRaw(argsRaw)
      };
    }

    const targetMatch = ABAP_METHOD_CALL_TARGET_PATTERN.exec(callExpr);
    if (targetMatch) {
      const callTarget = targetMatch[1].trim();
      const openIndex = callExpr.indexOf("(");
      const closeIndex = callExpr.lastIndexOf(")");
      if (openIndex < 0 || closeIndex <= openIndex || closeIndex !== callExpr.length - 1) {
        return null;
      }
      const argsRaw = callExpr.slice(openIndex + 1, closeIndex).trim();

      return {
        receivingTarget,
        callExpr,
        callTarget,
        argsRaw,
        sectionRawByName: parseMethodCallExpressionSectionRaw(argsRaw)
      };
    }

    const bareCallMatch = ABAP_BARE_METHOD_CALL_PATTERN.exec(callExpr);
    if (!bareCallMatch) {
      return null;
    }
    const argsRaw = bareCallMatch[2].trim();

    return {
      receivingTarget,
      callExpr,
      callTarget: bareCallMatch[1].trim(),
      argsRaw,
      sectionRawByName: parseMethodCallExpressionSectionRaw(argsRaw)
    };
  }

  function parseMethodCallExpressionSectionRaw(argsRaw) {
    const output = {
      exportingRaw: "",
      importingRaw: "",
      changingRaw: "",
      receivingRaw: "",
      exceptionsRaw: ""
    };

    const trimmed = String(argsRaw || "").trim();
    if (!trimmed) {
      return output;
    }

    const tokens = tokenize(`${trimmed}.`);
    if (!tokens.length) {
      return output;
    }

    const sectionByUpper = {
      EXPORTING: "exportingRaw",
      IMPORTING: "importingRaw",
      CHANGING: "changingRaw",
      RECEIVING: "receivingRaw",
      EXCEPTIONS: "exceptionsRaw"
    };
    const sectionSet = new Set(Object.keys(sectionByUpper));
    const markers = [];
    for (let index = 0; index < tokens.length; index += 1) {
      if (sectionSet.has(tokens[index].upper)) {
        markers.push({ sectionUpper: tokens[index].upper, startIndex: index });
      }
    }

    if (!markers.length) {
      output.exportingRaw = trimmed;
      return output;
    }

    for (let index = 0; index < markers.length; index += 1) {
      const marker = markers[index];
      const next = markers[index + 1];
      const segmentStart = marker.startIndex + 1;
      const segmentEnd = next ? next.startIndex : tokens.length;
      const segmentRaw = tokens
        .slice(segmentStart, segmentEnd)
        .map((token) => token.raw)
        .join(" ")
        .trim();
      const key = sectionByUpper[marker.sectionUpper];
      if (!key || !segmentRaw) {
        continue;
      }
      output[key] = output[key]
        ? `${output[key]} ${segmentRaw}`
        : segmentRaw;
    }

    return output;
  }

  function captureValue(tokens, startIndex, rule, source) {
    if (rule.name === "into" && /^\s*SELECT\b/i.test(String(source || ""))) {
      const raw = extractTopLevelClauseRaw(source, rule.afterTokens, [
        "FROM", "WHERE", "GROUP", "HAVING", "ORDER", "UP", "OFFSET", "PACKAGE", "UNION", "APPENDING"
      ]);
      return { raw, upper: raw.toUpperCase() };
    }
    if (rule.capture === "source") {
      const raw = extractTopLevelClauseRaw(source, rule.afterTokens, rule.stopTokensUpper);
      return { raw, upper: raw.toUpperCase() };
    }
    if (rule.capture === "rest") {
      const stopTokens = rule.stopTokensUpper || [];
      const parts = [];
      for (let i = startIndex; i < tokens.length; i += 1) {
        if (stopTokens.length && stopTokens.includes(tokens[i].upper)) {
          break;
        }
        parts.push(tokens[i].raw);
      }
      const raw = parts.join(" ").trim();
      return { raw, upper: raw.toUpperCase() };
    }

    const token = tokens[startIndex];
    return token ? { raw: token.raw, upper: token.upper } : { raw: "", upper: "" };
  }

  function matchesTokens(tokens, startIndex, expectedTokens) {
    if (startIndex + expectedTokens.length > tokens.length) {
      return false;
    }

    for (let offset = 0; offset < expectedTokens.length; offset += 1) {
      if (tokens[startIndex + offset].upper !== expectedTokens[offset]) {
        return false;
      }
    }

    return true;
  }

  function resolveUserDesc(descMap, descKey, valueUpper) {
    if (!descKey) {
      return "";
    }

    const map = descMap[descKey];
    if (!map) {
      return "";
    }

    return map[valueUpper] || "";
  }

  return {
    AbapObject,
    normalizeConfig,
    registerConfig,
    getConfigs,
    parseAbapText,
    parseAbapTextDetailed,
    isSelectLoopHeader,
    lexAbapSource,
    scanAbapStringTemplate,
    splitStatements
  };
});
