# Plan: official close-out of haskell-flows MCP — v1.0.0

**Terminal goal:** declare the official 1.0.0 version and publish it. Concretely: (1) fixes for the 5 dogfood findings with pinned regression tests, (2) the new `ghc_module(action=write_module)` verb (closes the E4 authorship gap), (3) a **verifiable triple dogfood** (raw HM driver + second small dogfood + session with a real opencode agent) with the E4 metric green and documented, (4) user bootstrap (`--doctor`, `docs/requirements.md`, scaffold with QuickCheck, quickstart in the README), (5) minimalist, sober README/docs + light root cleanup, (6) sober GitHub Actions (1 job per push, weekly deep checks, release by tag), (7) `v1.0.0` tag + GitHub Release with verified binaries (darwin-arm64, linux-x64, sdist, sha256). Framing: **stable close without a roadmap** — "v1.0.0 — stable, maintenance only". Windows: declared unsupported, honestly.

**Answer to the Maven question:** Haskell has Hackage (the Maven Central equivalent, publishing source *sdists* with `cabal upload`). For a binary the standard is tag + GitHub Release; the canonical version lives in the `.cabal` (`version: 1.0.0.0`). Hackage stays as a future option, outside this close.

**Runtime requirements (verified in code, the basis of the bootstrap):** hard = `ghc` + `cabal` (the embedded ghcide resolves the project via hie-bios→cabal; without cabal the IDE tools fail with a cradle error). Per feature with honest degradation = `hlint` (lint), `fourmolu`/`ormolu` (format), `hoogle` (import resolution). QuickCheck is per-project via cabal — today's create scaffold does NOT include it (a gap that 1.5 fixes). The server already auto-augments PATH (`~/.ghcup/bin`, `~/.cabal/bin`, `~/.local/bin`, homebrew) in `Mcp/PathBootstrap.hs`.

**Cross-cutting discipline (already in force):** no commit without `mcp-server-haskell/scripts/gate.sh t1` green; T2 before pushing; every e2e/probe run under `hangwatch` (verdict DONE/HANG, never bare); small commits per item; root-cause hypotheses backed by official source (e.g. ghcide attaches the parser's diagnostics to the `GetParsedModule` rule — the basis of fix 1.2).

---

## Wave 1 — Land what is pending + honesty fixes (server)

**1.0 — Commit the in-flight work.** Clean the DEBUG instrumentation out of `handleEval` (`src/HaskellFlows/Tool/IdeBacked.hs:800-845`: restore `firstRight evalRetry`, remove the EVAL-DEBUG logging — the clean version arrives in 1.4). Commit: FlowNestedModuleEval.hs + the registration in Main.hs + the cabal entry + `scripts/dogfood/mcpd.py` (repo-portable: spool as an argument). T1 → commit.

**1.1 — ghc_check without `action` → project.** `routeIde` (`IdeBacked.hs:188-193`): today, without an action it falls to the backstop. Change `otherwise` → `handleCheckProject` (the instructions promise `ghc_check((no args))`). Schema/description in `Tool/Check.hs` + golden `test/golden/tools-list.json` + e2e check `ghc_check {}`. T1 → commit.

**1.2 — Blindness to parse errors.** `ideDiagnosticsFor'` (`src/HaskellFlows/Ghc/IdeSession.hs:332-366`) reads only rule-diags from `TypeCheck` and `GetModSummary`; the parser publishes its own under `GetParsedModule` (not imported). Fix: import it, force it with an explicit `use`, concatenate (`tc <> ms <> parsed`). e2e regression FlowParseHonesty: parse-broken module → `check(action=module)` AND `check(action=project)` both fail (`overall=false`); promote with verify over parse-broken rolls back. T1 → commit.

**1.3 — Sweep of guides/hints mentioning retired tools.** **Prescriptive** references → the 12-tool vocabulary; the historical mentions "Wave 2b successor to …" are kept. Files: `Mcp/Guidance.hs:173-205` + `:238-315` (handshake ghc_workflow/ghc_toolchain → `ghc_session(action=status/help)`; ghc_refactor → ghc_edit; liveness ghc_quickcheck/ghc_property_store → ghc_property); `Tool/Suggest.hs:226-248` (hint "via ghc_load"); `Tool/Goto.hs:229-237`; `Tool/Info.hs:366-374`; `Tool/Workflow.hs` (keys `ghciAlive`→`sessionAlive` :541,624; scratchpad hints :574-584; loadStep/steps :637-667); `Mcp/WorkflowState.hs:238-364`; `Mcp/NextStep.hs:601-721`; `Tool/Deps.hs:148-151,540-552`; `Tool/CreateProject.hs:401-412` (hint teaching `path=` + auto-switch #256); `Tool/RemoveModules.hs`; `Tool/AddImport.hs`; `Tool/FixWarning.hs`; `Tool/Project.hs:164-167`; `Tool/Batch.hs:73`. Pinned tests to update IN THE SAME commit: `test/Spec/SuggestLaws.hs:128`, `WorkflowState.hs:209,313`, `WorkflowTool.hs:66`, `Progress.hs:106,116`, Spec.hs anchors. Golden in lockstep. `scripts/check-rules-freshness.sh:70-84`: extend `RETIRED_NAMES` with wave-2b (ghc_workflow, ghc_toolchain, ghc_load, ghc_refactor, ghc_scratch, ghc_quickcheck, ghc_property_store, ghc_check_module, ghc_check_project, ghc_add_import, ghc_modules, ghc_imports, ghc_hole, ghc_type, ghc_info, hoogle_search, ghc_fix_warning…). Cosmetic: e2e titles `Main.hs:179,269`. T1 → commit(s).

**1.4 — eval/suggest: surface the real cause of the anchor.** A clean replacement for the DEBUG: a fold that collects `(anchor, error)` from the chain; if no anchor typechecks, pick the first non-scope error (e.g. BadDependency) and attach it to the aggregated message. A pure, unit-tested helper. `IdeBacked.hs:800-845` (handleEval) and `:1089-1115` (handleSuggest). T1 → commit.

**1.5 — Scaffold with QuickCheck (bootstrap of the property loop).** `Tool/CreateProject.hs` `cabalFile` ~:355-365: add `QuickCheck >= 2.14` to the test-suite scaffold's build-depends. Update the unit tests asserting the cabal content (`test/Spec/CreateProject.hs`). T1 → commit.

## Wave 2 — `ghc_module(action=write_module)` (the only new surface feature)

Write a complete project module (new or overwrite) with the promote discipline: snapshot + write + compile-verify + rollback.
- `Mcp/Action.hs:248-257`: the `write_module` verb in the enum (`asExtraVerbs`), schema in `Tool/ModuleMgmt.hs` (fields `module`, `code`).
- Handler following the promote pattern: intercept in `routeIde` (`IdeBacked.hs:205-210`) → write with verify through the session (same session discipline as promote/add).
- Tests: unit (pure snapshot/rollback) + e2e FlowWriteModule: a new module compiles and shows up in check(project); overwriting an existing one; broken code → rollback + honest failed.
- Golden `tools-list.json` + `docs/TOOL_TAXONOMY.md` (the 12 tools are kept, the verb documented) — both CI-enforced. T1 → commit.

## Wave 3 — Triple dogfood (provable evidence, a requirement to tag)

**3.1 HM driver (the main one).** Driver fix: `body_of()` in `mcpd.py` strips the whole module header (multi-line export lists) — split after the `) where` line. Reset `playground/hm-dogfood-2/` + spool; the full HM loop **only via MCP**: `--doctor` smoke → create(path=) → add modules → write_module/promote (Syntax/Lexer/Parser/Pretty/Typecheck/Eval) → eval (flat and nested) → ≥3 properties persisted via `ghc_property` (verifies fix 1.5: properties with no extra step) → `ghc_check(action=project)` green. E4 metric from metrics.log: **≤25 calls, 0 protocol breaks, 0 zombies, ≥3 persisted props, cold-start ≤60s** (previous baseline ~50/5/2/0/592s).

**3.2 Second small dogfood (arithmetic-expr).** A small project (~10-15 calls): arithmetic expression parser with 1-2 properties (pretty/parse round-trip), same MCP-only protocol. Validates that the loop is not specific to the HM case.

**3.3 Session with a real agent (opencode).** Configure the MCP in the dogfood project's scope (opencode already exists in the repo — `opencode.json`), run a scripted session (opencode run) with the HM-lite task, capture the transcript. Score E4 from the transcript: did the agent follow the instructions' handshake? did it call only live tools? did it persist properties? This is the real test of the instructions/hints we fixed in 1.3.

**3.4 Document.** `docs/dogfood-2026-10-<date>.md`: E4 metrics table for the three runs + findings→fixes. T2 → commit + push.

## Wave 4 — Release engineering 1.0.0

1. **Version**: `haskell-flows-mcp.cabal` → `version: 1.0.0.0` + an honest description (12 tools, ghcide engine, stdio). `app/Main.hs:37-38`: `--version` today hardcodes "0.1.0.0" → align it to 1.0.0.0 (single-source: a version constant in one module). `cabal check` green.
2. **CHANGELOG.md**: a `## [1.0.0]` entry with the real arc (36→12 E4 condensation, ghcide as the single backend, ApiSession deleted, dogfood fixes, write_module, --doctor, QuickCheck scaffold, breaking: reduced surface with successor mapping→TOOL_TAXONOMY). Clean `[Unreleased]`.
3. **A single release flow**: delete `haskell-ci.yml` (it includes its duplicated embedded release job); `release.yml` becomes the only one (matrix darwin-arm64/linux-x64 + tar.gz + sha256 + sdist + publish). Unified naming `haskell-flows-mcp-{darwin-arm64,linux-x64}.tar.gz`; `docs/install.md` and the README must match.
4. **Sober CI**: `ci.yml` — push/PR to master (path-filter): 1 ubuntu job with the existing GHCR container, newest GHC, no shards: build + unit + e2e + hlint + `cabal check`, `timeout-minutes: 45`. `weekly.yml` — Sunday: 2-GHC matrix + coverage (ratchet) + bench gate + flakiness + package-quality; it replaces and deletes `bench-nightly.yml` + `flakiness-nightly.yml`. `release.yml`, `build-ci-image.yml`, `nix-flake.yml` are kept. Update branch protection's required checks (gh api).
5. Verify the new CI green on master before continuing.

## Wave 5 — User bootstrap (a verifiable first run)

1. **`--doctor` flag** (`app/Main.hs`): reuses the probes from `Tool/ToolchainStatus.hs` (gates: cabal/ghc/hlint; optional: fourmolu/ormolu/hoogle) and prints a sober ✓/✗ table + one-line remediation (ghcup/cabal install), exit 0/1. It is the answer to the "init file": it lives inside the binary, so it cannot go out of sync. Unit tests of the render.
2. **`docs/requirements.md`** (new, sober): a table of hard requirements (GHC 9.10–9.12 + cabal via ghcup, one curl line) vs per-feature optional ones (hlint→lint, fourmolu→format, hoogle→import resolution), a note on QuickCheck being per-project (included in scaffolds since 1.5; `ghc_deps add QuickCheck` for existing projects), PATH auto-bootstrap, env var table (`HASKELL_PROJECT_DIR` + timeout knobs), 2-step verification (`--doctor` → `ghc_session(action="toolchain")`).
3. T1 → commit.

## Wave 6 — Sober README/docs + root cleanup

1. **Root README rewritten** (~90 lines, no emojis, no marketing): what it is in one paragraph (MCP server for property-first Haskell development, 12 tools over ghcide), sober badges (CI, release, license), **Status: "v1.0.0 — stable. Maintenance only: bugfixes and GHC compatibility; no feature roadmap"**, table of the 12 tools, 4-step quickstart (prereqs ghcup → download the binary or `cabal install` → `--doctor` → MCP JSON config), the property-first loop in 4 steps, verification (tiers t0/t1/t2 + e2e count), architecture in ~6 lines, supported platforms with an explicit "Windows: not supported", links to docs/ (including requirements.md), BSD-3 license.
2. **`mcp-server-haskell/README.md` rewritten**: the operational mirror (install, wiring, short reference of the 12 tools with actions, dev loop with gate.sh, layout without ApiSession or stale figures).
3. **docs/**: create `docs/history/` and move the historical material (GHC-API-rewrite-plan, ghcide-spike-F0, ghcide-backend-F1, bench-cold-start, dogfood-2026-04-19×2, dogfood-2026-05-01, dogfood-2026-05-25, haskell-flows-mcp.pdf). Fix the figures in `install.md` (12 tools + asset naming + link to requirements.md), `flows.md` (12), `PERFORMANCE.md` (12), `.claude/rules/haskell-flows-mcp.md` (12). `TOOL_TAXONOMY.md` is already correct. Update the links.
4. **Light root cleanup** (before moving/ignoring: grep in CI/tests/scripts to confirm nothing references them): `.gitignore` for the playground scratch (hm-dogfood-2 and derivatives, regenerable), `spike-ghcide/` → `docs/history/spike-ghcide/`. Staying at the root: mcp-server-haskell/, docs/, scripts/, bench/, playground/ (fixtures only if something uses them), governance files, flake.nix (kept).
5. Commits per group (READMEs / docs history / figures / cleanup). T1 → commit.

## Wave 7 — Freeze and publication

1. `gate.sh t1` + `t2` fully green under hangwatch (100% with the new checks).
2. Push to master; sober CI green.
3. CHANGELOG with the final date → commit → **annotated tag `v1.0.0`** → push the tag → `release.yml` runs.
4. Release verification (provable): `gh release view v1.0.0` with assets (2 binaries + sdist + checksums); `curl` + `shasum -a 256 -c` from /tmp; `./haskell-flows-mcp --version` = 1.0.0.0; `--doctor` from the downloaded binary; stdio smoke (initialize + tools/list).
5. Final report: E4 table (3 runs), test count, release links.

## Success criteria (verifiable)

- T2 100% green with the new regression checks (parse-honesty, default-action, write_module, hints, doctor, QuickCheck scaffold).
- Triple dogfood E4 green: ≤25 calls / 0 breaks / 0 zombies / ≥3 persisted props / cold-start ≤60s (HM driver); the small dogfood the same, proportionally; the opencode session follows the handshake without calling retired tools.
- `cabal check` clean, the tools-list golden consistent, `--version` and `--doctor` working in the release binary.
- CI: 1 job per push (~15-20 min), weekly deep, a single release flow.
- Release v1.0.0 with downloadable assets verifiable by checksum (repairs the precedent of v0.1.0 with zero assets).
- Sober README/docs without retired names in prescriptive text or contradictory figures; bootstrap documented end-to-end (prereqs → doctor → MCP config); clean repo root.

## Known risks

- The parse-errors fix may uncover diagnostics in today-green scenarios → T2 and reconcile.
- The `tools-list.json` golden touches any schema/description change → lockstep (CI-enforced tests demand it).
- Branch protection: required checks change with the new CI → update with `gh api` without leaving the repo locked.
- `ghc_edit(action=import)` depends on an optional hoogle: if a dogfood exercises it without a local hoogle, expect `unavailable` and document it (do not install hoogle globally, to keep things clean).
- The opencode session depends on the model/agent available that day: if it cannot be run, degrade to the raw driver documenting the attempt — it does not block the tag, but it is reported honestly.
- Move tracked files (spike-ghcide, historical docs) with `git mv` to preserve history.
