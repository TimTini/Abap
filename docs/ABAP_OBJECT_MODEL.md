# ABAP Statement Coverage and Object Model

## Purpose

Capture the current parser/viewer contract and the canonical paths used by template work.

## Current architecture

- `shared/abap-parser.js` is the only parser source.
- `viewer/index.html` loads `viewer/configs.generated.js` plus the split service IIFEs under `viewer/app/...`.
- `viewer/app.js` only checks required services and starts bootstrap.
- `viewer/configs.generated.js` is generated from `configs/*.json`.
- `viewer/index.inline.html` is generated from `viewer/index.html`.
- Viewer runtime stays offline; no runtime network requests from `viewer/*`.

## Parser API and syntax layer

- `parseAbapText(content, configs, fileName)` remains the Viewer compatibility API and returns exactly `{ file, objects, decls }`.
- `parseAbapTextDetailed(content, configs, fileName)` additionally returns a source-positioned `Program` tree and ordered diagnostics. Its nodes are a syntax-oriented migration layer over the current object parser; they are not a complete, independent compiler AST yet.
- Grammar classification is grouped by statement family and runs before Viewer config selection for the explicitly enumerated forms. Config order must not decide a statement's grammar kind.
- Lexer spans distinguish comments, literals, pragmas, operators, and statement periods. The AST retains nested expressions, block/branch relationships, and exact source ranges, including multiple statements on one line and chained declaration items.
- Unsupported syntax remains locatable through `UnsupportedStatement` and `UNSUPPORTED_SYNTAX`; ambiguous SQL/internal-table forms are represented with an ambiguous kind and diagnostic instead of being silently guessed.
- See [the syntax inventory](ABAP_SYNTAX_INVENTORY.md) for the measured in-repository scope and [the gap report](ABAP_PARSER_GAP_REPORT.md) for what the parser does not validate.

## Object model

- Base parser output is a sparse `AbapObject` with `id`, `parent`, `objectType`, `file`, `lineStart`, `raw`, `block`, `extras`, `comment`, `keywords`, `values`, and `children`.
- Declaration binding enriches `values.*.declRef`, `values.*.decl`, `extras.*` argument items with `valueDecl` and `originDecls`, and condition operands with `leftOperandDecl` / `rightOperandDecl`.
- Unary `IS` predicates keep a synthetic right-side `SYSTEM` decl so the right operand stays visible in the model.
- `values.condition` stays backward-compatible as a single string plus first identifier decl binding; detailed condition parsing lives in `extras.*.conditions`.
- In Viewer Template cells, use `values.<name>.decl.finalDesc` (or the corresponding `extras.*.decl.finalDesc`) for an operand known to reference declared data. Use `values.<name>.finalDesc` when the cell must retain the resolved value text, including literals, unresolved identifiers, operators, and other expression parts.
- These `finalDesc` paths describe Viewer Template resolver behavior. `finalDesc` is not a stored parser JSON field, and `decl` does not guarantee a root/application declaration; value-entry paths can resolve through their expression-aware value description.
- For traced `PERFORM` params, use `originDecls[]` and the selected FORM source chain instead of assuming `decl` always points at the local `FORM_PARAM`.

## Conditional branches and method calls

In the legacy `objects` tree, an `IF` and each following `ELSEIF` or `ELSE` share the same parent. Each branch owns the statements in its body through its `children`. In the detailed AST, `If.children` contains the first body and `If.branches` contains the remaining branches in source order.

Static method calls support namespaced class names such as `/foo/cl_bar=>run( lv_a )`. Both a standalone call and a call assigned to a result use `CALL_METHOD` and `extras.callMethod`.

## FORM source-chain behavior

- `PERFORM` stays a leaf call statement.
- Every local `FORM` renders once in source order.
- When multiple active sources exist, every Template block in that FORM subtree exposes the same source selector.
- Changing one selector updates the whole FORM chain.
- Unresolved `PERFORM ... IN PROGRAM ...` stays unbound.

## Coverage notes

- `examples/deep_form_demo.abap` is the source-chain / trace sample.
- `examples/full.abap` is the broad coverage sample.
- The current bounded sample corpus contains 8 ABAP files, 891 parser objects and 103 distinct object kinds. Coverage is not equivalent to compiler or SAP-system syntax validation.

## Verification

- `node scripts/build-viewer-configs.js --check`
- `node scripts/sync-default-sample.js --check`
- `uv run python scripts/build-inline-viewer.py --check`
- `npm run test:parser`
- `npm run test:runtime`
- `npm run test:viewer`
- `node --check shared/abap-parser.js`
- `node --check viewer/app.js`
- `node tests/run.js parser`
- `node tests/run.js fast`
- `node tests/run.js full`

## Link sources

- `shared/abap-parser.js`
- `viewer/index.html`
- `viewer/app.js`
- `viewer/app/core/00-service-registry.js`
- `viewer/app/perform/01-perform-sources.js`
- `viewer/app/template/01-path-resolver.js`
- `tests/runtime-contracts.loader.test.js`
- `tests/runtime-contracts.offline.test.js`
- `examples/deep_form_demo.abap`
- `examples/full.abap`
