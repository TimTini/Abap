# ABAP Parser Viewer (offline)

Offline ABAP parser viewer with one canonical parser source and generated viewer artifacts.

Workflow:
1) Open `viewer/index.html` offline, paste ABAP or parser JSON, then click **Render**
2) Optionally edit **Descriptions**, tune templates in **Template Editor**, then copy template output or export/import template JSON

## Viewer (offline)
- Open: `viewer/index.html`
- Generated single-file build: `uv run python scripts/build-inline-viewer.py` → `viewer/index.inline.html`
- Input: paste ABAP or parser JSON and click **Render**
- After rendering ABAP, a dashed underline marks variables without a saved description override. A solid accent underline marks edited variables in the code and in Data’s **Technical ID** column. Hover over a name to see its declaration and edit the description directly. The copy icon copies the current field, including unsaved text. **Enter** saves, **Clear** removes the override and **Esc** dismisses the preview without saving. For procedure parameters, the preview follows the selected caller to its source field. Long lines scroll horizontally while the line numbers stay in place.
- Optional:
  - **Descriptions**: edit variable descriptions (saved in browser localStorage). When another declaration on the selected call branch uses the proposed description, Data and Template list its name, scope, and source line before saving.
  - In **Data → Filter**, select the declaration types to display. In **Settings**, edit one name normalization rule per line using Tab between the code, template and optional `# label`.
  - In **Data → Storage JSON**, edit and save description overrides for the selected ABAP program. To free browser storage, select an older program and delete its saved overrides.
  - **Template Editor**: edit a template key as JSON, view changes in Live preview, then Apply to save in browser localStorage.
  - In **Settings**, use **Export config** or **Import config** to back up or restore Viewer configuration. **Reset default** restores the built-in templates.

## Add / change statement rules (single source of truth)
- Source rules: `configs/*.json`
- Regenerate viewer configs after editing rules:
  - `node scripts/build-viewer-configs.js`
- Verify generated artifacts:
  - `node scripts/build-viewer-configs.js --check`
  - `uv run python scripts/build-inline-viewer.py --check`
- Viewer consumes the generated bundle: `viewer/configs.generated.js`
- Canonical parser source: `shared/abap-parser.js`
- Guide: `RULES.md`
- Object model and canonical path guide: `docs/ABAP_OBJECT_MODEL.md`
- SAP-latest syntax coverage audit and known gaps: `docs/ABAP_SYNTAX_AUDIT.md`
- Parser coverage report for the default sample: `docs/ABAP_PARSER_GAP_REPORT.md`
- Unsupported parser groups and implementation checklist: `TODO.md`

## AI / Agent notes
- Start with the symptom and its focused regression. Paths below are relative to the repo root.

  | Symptom | Read these symbols in order | Run from the repo root |
  | --- | --- | --- |
  | Statement missing or under the wrong parent | `shared/abap-parser.js` → `parseStatementModel`, `parseStatements`, `parseStatement`. Inspect the matching rule in `configs/`. Use `parseAbapTextDetailed` for the syntax tree and diagnostics. | `node tests/run.js parser statements` |
  | A description disappears in a Template cell | `viewer/app/parser/01-parser-controller.js` → `parseFromTextarea`, then `viewer/app/descriptions/01-normalize-and-desc.js` → `resolveValueLevelFinalDesc`, then `viewer/app/template/01-path-resolver.js` → `resolveTemplatePathValue`. | `node tests/run.js viewer inline-field-symbol-paths` |
  | Selecting a PERFORM call leaves the wrong FORM values | `viewer/app/perform/01-perform-sources.js` → `selectPerformSourceCandidate`, then `viewer/app/template/01-path-resolver.js` → `remapTemplateDeclForPerformSource`. | `node tests/run.js viewer perform-source-picker` |
  | Viewer fails to start | Check script order in `viewer/index.html`, then `viewer/app.js` and the first source file named in the stack. | `node tests/run.js runtime loader` |
  | Config import or export changes settings | In `viewer/app/template/01-path-resolver.js`, start with `validateAndPrepareViewerConfigBundle` and `applyViewerConfigImport`. | `node tests/run.js viewer config-export` |
  | Template Editor edits, draft preview or Excel paste | Start in `viewer/app/template/02-form-editor.js`. Clipboard payload parsing and serialization live in `viewer/app/template/00-excel-roundtrip.js`. | `node tests/run.js viewer template-excel-roundtrip` |

  To find one implementation and its callers, run e.g. `rg -n 'selectPerformSourceCandidate' viewer/app tests`. The focus names for each suite are listed in `tests/registry.js`. Default `rg` searches skip the inline HTML and generated config bundle.

- Local agent guide: `AGENTS.md`
- Template placeholders must use canonical schema paths.
  - Do not rely on runtime typo correction for template paths.
  - Use `Paths` in Template tab or `__DUMP_VALUES__` to inspect available `path = value` before editing.
- Current samples:
  - `examples/deep_form_demo.abap`
  - `examples/full.abap`
- Minimum check before finishing changes:
  - `npm run test:fast`
  - `npm test` before release
  - `node scripts/build-viewer-configs.js --check`
  - `node scripts/sync-default-sample.js --check`
  - `uv run python scripts/build-inline-viewer.py --check`
  - `node --check shared/abap-parser.js`
  - `node --check viewer/app.js`

## Examples
- Extended flight operations / source-chain sample: `examples/deep_form_demo.abap`
- Full coverage sample: `examples/full.abap`
