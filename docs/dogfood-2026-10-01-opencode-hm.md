# Dogfood: Hindley-Milner 100% via MCP — opencode session (2026-10-01)

Agent: GLM-5.3 via opencode, guided exclusively by the MCP protocol (own
stdio harness: FIFO + detached daemon; zero use of the host's Write/Read
over the project, except where "forced protocol break" is noted).

Project: `playground/hm-opencode` — lexer, recursive-descent parser,
Algorithm W with let-polymorphism, pretty-printer, evaluator. 8 modules,
~330 generated lines. Final result: `ghc_gate` green
(300× roundtrip + 2 properties, `cabal test` pass).

## Executive summary

The loop *can* be completed, but the flagship pipeline (suggest →
quickcheck → property-store auto-persist) **never worked end-to-end**.
The properties that did run (and found real bugs: counterexample
`EVar ""`) did so through `cabal test` via `ghc_gate`, that is, through
the path any agent without the MCP already has. The MCP's net value in
this session came down to: scaffold + stubs + compile-verify of promotes +
aggregate gates + above all **the envelope's honesty when it works**.

## Metrics

| Metric | Value |
|---|---|
| MCP calls (harness, 3 daemons) | ~50 (47 counted by the server + restarts) |
| Tools used / 36 | **14 (39%)** |
| Most used tool | `ghc_scratch` (16) |
| Protocol breaks forced by design | **5** (manual imports ×3, manual Arbitrary instances, manual Spec.hs) |
| MCP bugs found | 24 numbered (F1–F27, see below) |
| Properties persisted by the MCP | **0** (the 300 passes went through cabal test) |
| Session wall time | ~42 min (incl. 10 min cold-start and 12 min lost to zombie batches) |

## Flow followed (the one prescribed by initialize.instructions)

1. `ghc_workflow(status)` → `ghc_toolchain(status)` → `ghc_workflow(help)`
2. `ghc_project(create)` → `ghc_batch` chain: deps → modules → load
3. Authorship: `ghc_scratch(write)` → `check` → `promote` per module
4. `ghc_check_project` / `ghc_check_module` gates
5. `ghc_suggest` → `ghc_arbitrary` → `ghc_quickcheck` (broken pipeline, see F22–F26)
6. Rescue: real properties in `test/Spec.hs` + `ghc_gate`
7. `ghc_workflow(post-mortem)`

## Findings

### Critical (block or kill confidence)

- **F13/F15 — Zombie transport**: a JSON-RPC line >~4–8KB kills the
  transport's reader thread. The daemon stays alive (fifo open, writes
  accepted) but never processes anything: no error, no log, no exit.
  Every later request is lost in silence. Reproduced twice; the exact
  threshold is pending (autopsy: `Mcp/Transport.hs`).
- **F14 — 10-minute cold-start**: the first tool call after boot with a
  real cabal project = 592s (it compiles the project's deps via a cabal
  subprocess, daemon at 0% CPU meanwhile). With no progress signal: an
  agent concludes "MCP is dead" (it happened to us). Warm: 14ms.
- **F23 — Ill-typed suggestion with HIGH confidence**: the roundtrip
  engine generated `prettyExpr (parseExpr x) == Right x` (backwards; it
  does not even typecheck). The prescribed flow is to copy it as-is into
  quickcheck → it fails.
- **F24 — Self-inflicted wiring**: `ghc_quickcheck`'s compile context
  does not resolve the modules that `ghc_modules(add)` itself registered
  (`Hm.Lexer/Hm.Syntax not in other-modules`,
  `Could not find module HmOpencode`).
- **F25 — Single-module context**: cross-module properties (Arbitrary in
  Spec, parseExpr in Parser, prettyExpr in Pretty) do not compile under
  any possible `module=`. The README's canonical use case (a 5-module
  evaluator) would be just as impossible.
- **F26 — False architectural claim**: "no GHCi subprocess", yet
  `.haskell-flows/shim/ghc-shim.sh` exists and intercepts
  `ghc --interactive` (captures argv and exits 0). The model is a
  shim+subprocess mix, not pure in-process (see
  `docs/GHC-API-rewrite-plan.md`).
- **F20 — Phantom promote**: `scratch(promote)` of a **nonexistent**
  entry returns `ok` doing nothing (it happened to us with
  hm-lexer/pretty/eval after fail-fast batches). A white lie of the
  envelope.

### Major (erode the loop)

- **F16 — Import deadlock (the central UX finding)**:
  `add_import` only injects into the GHCi context and its textual
  remediation is "paste the import line at the top of your .hs file" —
  violating its own invariant "never edit .hs by hand". Combined with F9
  (promote does not splice the entry's `imports`) ⇒ **there is no blessed
  path to create a module that needs new imports**. It forced 3 of the 5
  protocol breaks.
- **F9 — check→promote asymmetry**: `scratch(check)` applies the entry's
  imports; `promote` discards them → check green, promote red.
- **F22 — Asymmetric sibling-awareness**: the roundtrip fires from the
  parser (`suggest(parseExpr)`) but the printer (`suggest(prettyExpr)`)
  receives 0 suggestions with a generic hint.
- **F10 — hoogle as a hard gate**: `add_import` demands an indexed
  hoogle even for fully qualified imports (and without it: status failed
  in the initial handshake of a fresh machine).
- **F5 — `project(create)` scatters the project** in the root
  project-dir (no subdir): 2 projects in the same dir collide.
- **F8 — fail-fast batch without detail**: 1 failure skips N dependent
  actions with no visible summary of the cut.

### Minor / UX

- **F1**: `toolchain(status)` = failed because hlint is missing (a fresh
  machine, first impression = a wall). `partial` exists but is not used
  here.
- **F2**: self-contradictory staleness warning (negative newerBy,
  "restart to pick up" when the referenced binary is older; a frozen
  value).
- **F3**: `workflow(help)`: generic steps contradicting the phase
  (pre-scaffold suggests ghc_load).
- **F7+**: atomic rollback of promote works (verified twice).
- **F17**: inconsistent compile vocabulary: `ok` /
  `ok-with-pre-existing-errors` / `None`.
- **F18**: failure-path nextStep carrying success text ("gate is green,
  run ghc_gate") over a red check_project.
- **F19**: warnings = module "failed" (3 Eval warnings → failed): hygiene
  mixed with correctness; "4 failed" when there were 2 real errors.
- **F21**: `ghc_arbitrary`'s template does not cascade to nested types
  (it forgets `Arbitrary Literal`) and is paste-based.
- **F27**: `post-mortem.error_streak = 0` after multiple session failures;
  `passed_properties = 0` despite 300 passes (the accounting only sees its
  own tools).

## Forced protocol breaks (all documented by F16/F21/F24)

1. Imports of 6 modules written by hand (the tool prescribes it).
2. `Arbitrary` instances pasted by hand (paste-based template).
3. `test/Spec.hs` rewritten by hand for the gate rescue.
4. Fix of a dangling `genIdent` (a genuine agent error; the gate caught
   it).

## What worked well (so it is not lost)

- Uniform envelope: `status`/`error.kind`/`remediation` — when there is an
  error, the remediation is actionable (F6+ corrected `target_module` on
  the fly).
- `ghc_scratch(check)`: type-check of a hypothesis without touching the
  disk: fast and clear. The scratch→promote concept is good; the imports
  implementation kills it.
- `ghc_gate`: per-gate steps with command/exit/duration/stderr inline. The
  clearest gate UX of the whole toolkit.
- Structured GHC diagnostics (code, line, column, suggested fix) in
  check_module/promote.
- `ghc_arbitrary`'s template with correct sized/frequency (except the
  F21 cascade).

## Inputs for the autopsy (Stage 3)

1. `Mcp/Transport.hs`: reader line-buffer — confirm the limit and the
   silent exception (F13/F15).
2. `Tool/QuickCheck*` + shim: compile context, why the test component
   fails (F24/F26).
3. `Tool/Suggest*` engines: generation of the inverted roundtrip (F23),
   sibling asymmetry (F22), regex over type strings (known).
4. `Tool/Scratch.hs` + `Tool/Refactor.hs`: promote of nonexistent entries
   (F20), discarded imports (F9).
5. `Mcp/NextStep.hs`: failure-path routing (F18).
6. `Tool/AddImport.hs`: why hoogle is a hard gate (F10).

## E2 conclusion

An LLM with this MCP builds Haskell more slowly than without it (because
of protocol breaks and zombies), except at two moments: the
**scaffold+stubs+registry** and the **aggregate gate with structured
output**. The differential promise (property-first loop with auto-persist)
is today unusable on real multi-module projects. The real used surface
(14 tools) and the dependency pattern between findings (everything
converges on: file authorship, compile context, and transport) are the
basis of the Stage 4 condensation proposal.
