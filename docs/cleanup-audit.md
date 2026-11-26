# Cleanup audit — what gets pruned, what stays (2026-10-02)

Method: full cross-referencing of imports (src/test/e2e), registry
dispatch, cabal exposed-modules, real LOC. No opinions — evidence.

## Wave 1 — Executed (zero surface change)

| Deleted | Evidence |
|---|---|
| `Tool/PropertyLifecycle.hs` (44 LOC) | **0 importers** in the whole repo; the comment justifying it ("tests still exercise it") was stale — no test imports it |
| `Mcp/ErrorKind.hs` (~70 LOC) | Legacy 3-value enum; Envelope has the real one of 26. Only `Server.toolException` used it (folded: it now takes `Env.ErrorKind` directly) + 4 tests of the legacy enum itself (deleted) |
| `spike/` + `spike-target/` + the `spike-ghc-api` exe | Historical spike of the rewrite ALREADY completed (phases 0-7 landed); 0 refs in scripts/CI; the knowledge lives in `docs/GHC-API-rewrite-plan.md` |
| `docs/TODO-parallel-e2e.md` | Its successor declares it obsolete ("becomes obsolete when this plan is executed") and the plan was executed |

Result: green build, 700+ tests PASS (−4 tests of the dead enum).

## Wave 2 — Proposal: surface condensation 36 → 12 (break v0.3)

The 36 names are already 25 composites with inherited sub-handlers
(evidence: ToolName.hs documents the #94 merges). The consolidation
finishes the work already started. Map with module destinations:

### Stay (7, no rename)
`ghc_project` (256+432+259+434 already merged), `ghc_deps` (+DepsExplain
fold 500), `ghc_gate` (483), `ghc_explain_error` (513),
`ghc_batch`, `ghc_eval` (ghcide route), `ghc_suggest` (472)

### Merges (5 new tools absorb 14)
| New | Absorbs | Modules and LOC |
|---|---|---|
| `ghc_check` | check_module + check_project + lint | CheckModule+CheckProject+Lint (~1.4k) |
| `ghc_property` | quickcheck + property_store + arbitrary | QuickCheck 1042 + PropertyStore 179 + Arbitrary + PropertyAudit 538 + QuickCheckExport 592 + Regression 402 (they stay as actions) |
| `ghc_session` | workflow + toolchain + imports | Workflow 782 + Toolchain 109+235+92 + Imports 129 |
| `ghc_edit` | refactor + add_import + apply_exports + fix_warning + format | Refactor 719 + AddImport 367 + ApplyExports + FixWarning 584 + Format 238 (Move 784 **dies** — move_symbol is deprecated) |
| `ghc_module` | modules + scratch-promote | Modules 154 (+AddModules/RemoveModules 494+494 are already internal actions); Scratch 933 **dissolves** into write |

### Delete outright (7 tools, ~2.5k LOC src)
`ghc_lab` (563), `ghc_witness` (508), `ghc_perf` (537 — Bench/ is left
orphaned: review), `ghc_coverage` (362 — Parser.Coverage dies with it),
`ghc_hole`, `ghc_type`, `ghc_info`, `ghc_browse`, `ghc_complete`,
`ghc_goto`, `ghc_doc`, `ghc_load`, `hoogle_search` — the inspect ones go
to `ghc_inspect(action=…)` ONLY type/hole/browse/doc if ghcide gives them
for free; the rest dies (the host's LSP already serves it). `ghc_load`
dies: on the ghcide backend the concept "load" does not exist (shake
makes it reactive); on legacy, check already covers it.

### Mandatory collateral work (Wave 2b)
- `ToolName` enum + `Registry` (36 → 12 handlers)
- `initialize.instructions` (situation→tool is regenerated)
- `NextStep.hs` 1332 LOC: routes per ToolName — table rewrite
- e2e: 79 scenarios → rewrite the dead-tool ones (~half)
- tests: of 88 Spec/* files, the deleted-tool ones die
  (estimate ~30 files)
- README/badges/TOOL_TAXONOMY/flows.md
- Estimate: 2-3 sessions

## Wave 3 — Infra that dies LATER (gated by F3, not before)

| Piece | Death trigger |
|---|---|
| `Ghc/CabalBootstrap.hs` + shim | F3: property pipeline over ghcide (the cabal-repl vehicle dies) |
| `Parser/QuickCheck.hs`, `Parser/Error.hs` (GHC output regex) | F3/F4: structured ghcide diagnostics |
| `Ghc/ApiSession.hs` (1837) | F4 complete: when the 12 tools run 100% ghcide |
| cabal deps: `regex-tdfa`, `scientific`(?) | when the parsers die |

## Pending decision (the only one)

Wave 2 breaks the wire contract (36→12 without aliases, per E4). With a
current user base of ~0 the break costs nothing today and costs a lot
tomorrow. Recommendation: **straight into master** (no v0.3 branch), tag
`v0.2.0` before the break as a farewell to the old surface.
