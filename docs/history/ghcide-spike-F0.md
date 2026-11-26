# F0 — ghcide-as-library spike: VERDICT PASS (2026-10-02)

`mcp-server-haskell/spike-ghcide/` — runnable reproducer:
`cabal run exe:spike-ghcide -- target` → prints the A/B/C gate.

## Result

```
== [A] embed + diagnostics      PASS   (2 typechecks: 0.91s; IdeCommand boot: ~10ms)
== [B] per-component sessions   PASS   (QuickCheck: test=OK / lib=hidden-package)
== [C] in-process execution     PASS   (pure 1+1→2 in lib; IO sample' QuickCheck in test)
== total spike wall time: 2.2s
```

**What B proves (the heart of the gate):** the `test:spike-test`
component's session resolves `Test.QuickCheck` and the `lib:spike-target`
component's does NOT ("member of the hidden package"). This is exactly
the "cabal-aware package resolution" that the original rewrite plan
documented as a blocker and that today breaks `ghc_quickcheck` in
multi-module projects (F24 of the dogfood). ghcide 2.15 + hie-bios 0.21
delivers it.

## Verified API recipes (direct input for F1)

1. **Embed without LSP**: `Development.IDE.Main` with
   `defaultArguments recorder root mempty` and
   `argCommand = Custom (IdeCommand (ideState -> IO ()))`.
   `defaultMain` blocks; the IdeCommand receives the live IdeState.
2. **Recorder**: `makeDefaultStderrRecorder Nothing` +
   `cmapWithPrio (pretty :: Log -> Doc ())` to obtain
   `Recorder (WithPriority Log)`.
3. **Cradle**: an EXPLICIT hie.yaml (`cradle: cabal:` with path→component).
   Without hie.yaml the implicit-cradle degraded to direct/base-only with
   empty cradle-error diagnostics. ⇒ **F1: the MCP's scaffold must always
   generate hie.yaml**.
4. **Session for interactive eval/typecheck**: the `GhcSessionDeps` rule
   (NOT `GhcSession` — with GhcSession setContext dies with
   `lookupFinderCache: tried to lookup home module`).
5. **Runner**: `Development.IDE.GHC.Util.evalGhcEnv :: HscEnv -> Ghc b -> IO b`
   + `setContext [IIDecl <target>, IIDecl Prelude]` (Prelude is NOT
   implicit in that context) + `compileExpr` + `unsafeCoerce`.
6. **Diagnostics**: `getDiagnostics :: IdeState -> STM [FileDiagnostic]`
   (STM!), `FileDiagnostic` is a record (`fdFilePath`, `fdLspDiagnostic`);
   severity via `_severity == Just DiagnosticSeverity_Error`.
7. **Timeouts**: `System.Timeout` works over `evalGhcEnv`+compileExpr
   (the IO QuickCheck run ran under the same 30s budget).

## Startup metrics (M1, to compare against the current MCP)

| Metric | Current MCP (ApiSession) | ghcide spike |
|---|---|---|
| Boot until a usable tool | 592s (cold, compiles deps via subprocess) | ~1s (cradle cached) |
| Typecheck a simple module | ~300-3000ms | ~450ms each |
| Diagnostics | regex over stderr | structured (severity/range/code) |
| Components | 1 only (lib) — test impossible | N components via hie.yaml |

## Own bugs caught during the spike (credit to the gate)

- `generate` is `IO`, not pure (B failed until we noticed).
- `unGen`/`arbitrary` not re-exported by `Test.QuickCheck`.
- `setContext` without Prelude → `Int` out of scope.

## Gate decision (per the F0 plan)

A+B+C green ⇒ **go ahead with F1** (IdeSession adapter + flag
`HASKELL_FLOWS_BACKEND=ghcide`). The HLS-subprocess fallback is NOT
needed. Scope note: the cold-start WITH project dependency compilation is
still unmeasured (here the target was already built — F2's warmup must
cover that case with observable progress).
