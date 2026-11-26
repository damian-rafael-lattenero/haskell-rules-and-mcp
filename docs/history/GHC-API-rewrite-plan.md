# Plan: migrate the MCP from a `ghci` subprocess to the in-process GHC API

> Self-contained document. Read it from start to finish before beginning.
> No memory of previous sessions required.

## Context

**What this repo is**: [haskell-rules-and-mcp](https://github.com/damian-rafael-lattenero/haskell-rules-and-mcp) is an MCP server in Haskell for Haskell development with LLMs (Claude Code / Cursor / etc). It exposes ~25 tools (ghc_load, ghc_eval, ghc_check_module, ghc_refactor, ghc_deps, ghc_quickcheck, etc.) that wrap the Haskell toolchain (GHCi, cabal, hlint, hoogle).

**Current state (master @ 060caca+)**: 233 e2e checks green, 4 real bugs caught (A/D/G/H documented in the git log), 11 adversarial scenarios. Robust suite. Dev loop: 127s with `HASKELL_FLOWS_E2E_SKIP_SLOW=1`; CI: ~200-220s. We tried parallelism — failed because of cabal repl limitations. Debt documented in `docs/TODO-parallel-e2e.md` (that doc becomes obsolete when this plan is executed).

**What we are doing here**: replace the `cabal repl` / `ghci` subprocess with the **in-process GHC API** (the same pattern as HLS and ghcid). That unlocks 7 concrete UX benefits for LLM agent users, not just a test speed-up.

## Target benefits (the 7 that justify the rewrite)

| # | Benefit | Quantification |
|---|---|---|
| 1 | Session cold-start: 5-8s → <1s | Every first call in a new session |
| 2 | Structured errors (typed SourceError) vs regex-over-stdout | Better diagnostics → better LLM fixes |
| 3 | Real parallelism of the LLM's tool calls | N HscEnvs in parallel, no contention |
| 4 | Incremental reload (only the modules that changed) | Medium-large projects: faster iteration |
| 5 | Multi-session support (N isolated sessions) | Future features: compare branches, etc. |
| 6 | More precise introspection (lookupName vs parsing `:i`) | Less ambiguity in the info tool |
| 7 | Cross-GHC robustness (stable GHC API) | Fewer special cases in parsers |

**Accepted risks**: ~2000-3000 LOC of rewrite, a direct dependency on the `ghc` package (ties us to specific GHC versions), risk of behavior regressions across 25 tools.

## The current architecture (before the rewrite)

```
┌─ MCP Server (Haskell proc) ──────────────────┐
│  ┌─ MVar (Maybe Session) ────────────┐      │
│  │  ┌─ Session ────────────────────┐ │      │
│  │  │  ProcessHandle (cabal repl) │ │      │
│  │  │  stdin/stdout/stderr pipes  │ │      │
│  │  │  TVar Text buffer           │ │      │
│  │  │  TVar SessionStatus         │ │      │
│  │  │  TMVar () (lock)            │ │      │
│  │  └─────────────────────────────┘ │      │
│  └──────────────────────────────────┘      │
│           ▲                                  │
│           │ all 25 tools share 1 session    │
│           │                                  │
│  ghc_type → `:t expr` → parse stdout       │
│  ghc_info → `:i name` → parse stdout       │
│  ghc_load → `:l path` → parse diagnostics  │
│  ghc_eval → `expr`    → parse output       │
│  (etc.)                                      │
└──────────────────────────────────────────────┘
           │ sentinel-framed over stdio
           ▼
       [cabal repl → ghci subprocess]
```

**Current key files**:
- `mcp-server-haskell/src/HaskellFlows/Ghci/Session.hs` — the Session type + startSession + executeNoLock + drainHandle. 480 LOC.
- `mcp-server-haskell/src/HaskellFlows/Ghci/Sentinel.hs` — framing protocol (sentinel string).
- `mcp-server-haskell/src/HaskellFlows/Mcp/Server.hs` — has `srvSession :: MVar (Maybe Session)` + getOrStartSession + evictSession.
- `mcp-server-haskell/src/HaskellFlows/Tool/*.hs` — 25 tools, each importing Session and calling `execute`, `loadModuleWith`, `typeOf`, `infoOf`, `evaluate`, `runProperty`.
- `mcp-server-haskell/src/HaskellFlows/Parser/*.hs` — ghci output parsers (Error, Hole, Type, Coverage, QuickCheck, TypeSignature).

**What we will preserve**:
- The `Session` type (opaque) and its invariants (Alive/Overflowed/Dead)
- The tools' API (JSON schemas + tool names) — **zero breaking change** for the LLM client
- The e2e test harness (216+ checks)

**What we will replace**:
- The Session producer: `startSession` goes from "spawn cabal repl" to "boot an HscEnv in-process"
- The parsers that regex-match ghci stdout: they move to building JSON from GHC API structures

## Target architecture (post-rewrite)

```
┌─ MCP Server ─────────────────────────────────────────┐
│  ┌─ MVar (Maybe GhcSession) ─────────────────┐      │
│  │  ┌─ GhcSession ──────────────────────────┐│      │
│  │  │  IORef HscEnv (GHC.API state)        ││      │
│  │  │  IORef (Map ModuleName ModSummary)   ││      │
│  │  │  MVar () (lock — still needed)       ││      │
│  │  │  Optional: Session (fallback ghci    ││      │
│  │  │    subprocess for ghc_quickcheck,   ││      │
│  │  │    ghc_regression, ghc_determinism)││      │
│  │  └──────────────────────────────────────┘│      │
│  └──────────────────────────────────────────┘      │
│                                                      │
│  ghc_type → GHC.exprType → render PprStyle         │
│  ghc_info → GHC.lookupName → structured JSON       │
│  ghc_load → GHC.load → SourceError[] → JSON        │
│  ghc_eval → GHC.compileParsedExpr + run → JSON     │
│  ghc_quickcheck → subprocess ghci (dual path)      │
│  (etc.)                                              │
└──────────────────────────────────────────────────────┘
```

**The dual path for QuickCheck/Regression/Determinism** is the architectural concession: QuickCheck needs runtime execution, randomization, shrinking — all of which work better in a `ghci` subprocess than through the in-process GHC API. The other 22 tools migrate to full in-process.

## Phases — multi-session execution

Every phase is **independently committable** and leaves master green. The phases are additive: the new infra coexists with the old one until Phase 7 (cleanup).

### Phase 0 — GHC API spike (1 session, 1-2h)

**Goal**: prove we can boot an `HscEnv` in-process, load a module, and run a typical query (`:t expr`).

**Steps**:
1. Create the branch `claude/ghc-api-spike`.
2. Add to `haskell-flows-mcp.cabal` (library stanza):
   ```
   , ghc               >= 9.10 && < 9.13
   , ghc-paths          >= 0.1 && < 0.2
   ```
   `ghc-paths` provides the default libdir without hardcoding it.
3. Create `mcp-server-haskell/spike/GhcApiSpike.hs`:
   ```haskell
   module Main where
   import GHC
   import GHC.Paths (libdir)
   import GHC.Driver.Session (DynFlags(..))
   import Control.Monad.IO.Class (liftIO)

   main :: IO ()
   main = runGhc (Just libdir) $ do
     dflags <- getSessionDynFlags
     _ <- setSessionDynFlags dflags
     -- Add a target (a Haskell source file)
     target <- guessTarget "spike-target/src/Demo.hs" Nothing Nothing
     setTargets [target]
     _ <- load LoadAllTargets
     -- Query the type of an expression
     ty <- exprType TM_Inst "map (+1)"
     liftIO $ putStrLn $ "exprType result: " ++ show ty
   ```
4. Create a minimal target `spike-target/src/Demo.hs`:
   ```haskell
   module Demo (greet) where
   greet :: String -> String
   greet x = "Hello, " ++ x
   ```
5. Compile + run. Verify that `exprType` returns something reasonable.

**Success criterion**: the spike prints the type of `map (+1)` without crashing. It confirms that:
- The `ghc` package compiles with our toolchain (GHC 9.12.2 + cabal 3.12.1.0)
- `runGhc Nothing libdir` starts an HscEnv
- `load LoadAllTargets` works over a simple module
- `exprType` returns a typed structure

**If it fails**:
- If `ghc` does not resolve: try an explicit pin to the installed GHC version (`ghc == 9.12.2`).
- If `libdir` is not found: `GHC.Paths.libdir` should give the path; the alternative is the env var `NIX_GHC_LIBDIR` or detecting it via `ghc --print-libdir`.
- If `load` fails with "cannot find Demo": the `targetContents` argument is `Nothing`, so it may need the source passed explicitly.

**Deliverable**: a branch with the working spike, a screenshot/log of the output. No merge.

### Phase 1 — Parallel `GhcSession` infrastructure (1 session, 3-4h)

**Goal**: create the new `GhcSession` type + `startGhcSession` / `killGhcSession` **next to** the existing `Session`. The server holds both. No tool migrates yet.

**Files to create**:
- `mcp-server-haskell/src/HaskellFlows/Ghc/ApiSession.hs` — new module with:
  ```haskell
  data GhcSession = GhcSession
    { gsEnvRef   :: !(IORef HscEnv)    -- mutable GHC API state
    , gsLibdir   :: !FilePath
    , gsLock     :: !(MVar ())          -- serialise writes to envRef
    , gsProject  :: !ProjectDir
    }

  startGhcSession :: ProjectDir -> IO GhcSession
  killGhcSession  :: GhcSession -> IO ()
  withGhcSession  :: GhcSession -> Ghc a -> IO a
  -- withGhcSession runs a Ghc action under the lock, reads the HscEnv,
  -- executes, and writes the new HscEnv into the IORef
  ```

**Files to modify**:
- `mcp-server-haskell/src/HaskellFlows/Mcp/Server.hs`:
  ```haskell
  data Server = Server
    { ...
    , srvSession      :: !(MVar (Maybe Session))      -- legacy
    , srvGhcSession   :: !(MVar (Maybe GhcSession))   -- new
    , ...
    }
  ```
  + `getOrStartGhcSession` / `evictGhcSession` analogous to the Session ones.
- `mcp-server-haskell/haskell-flows-mcp.cabal`: add the new module to `exposed-modules`.

**Success criteria**:
- The build is green
- The 233 e2e tests keep passing (nobody uses `GhcSession` yet)
- A new unit test in `test/Spec.hs` shows that startGhcSession → exprType → killGhcSession works

**Estimate**: 3-4h. 80% is boilerplate wiring; the real meat is understanding the right DynFlags for our target.

### Phase 2 — Migrate the simple read-only tools (1 session, 4-5h)

> **Finding (post-Phase-1 derisk, master @ e56bb58)**: porting an
> isolated "read-only" tool breaks the e2e scenarios that chain
> `ghc_load` → `ghc_type(localBinding)`. `ghc_load` still writes to the
> legacy `Session` while the migrated tool would read from `GhcSession`
> — two parallel universes. **Options to resolve**:
>
> 1. **Merge Phase 2 + Phase 3** into one session (~9-11h): migrate
>    `load` + the 6 read-only ones together. Guarantees shared state in
>    the same session.
> 2. **Auto-load on boot** in `startGhcSession`: parse `.cabal`, extract
>    `exposed-modules`, run `setTargets + load` on the first
>    `withGhcSession`. Equivalent to `cabal repl`'s init script. Adds
>    ~1-2h to Phase 2 and decouples it from Phase 3.
> 3. **Dual-write of load**: `ghc_load` invokes both sessions until
>    Phase 3 migrates. Simple but adds coupling that must be cleaned up.
>
> The unit test `ghc-api: HscEnv persists across withGhcSession calls`
> (test/Spec.hs) proves the load-once-query-many invariant, so any of
> the 3 options is technically feasible.

**Goal**: port the 6 simplest tools (read-only, no state change) to `GhcSession`. The legacy `Session` keeps existing for the other tools.

**Tools to migrate** (in increasing order of complexity):
1. `ghc_type` — `Tool.Type` — today it parses `:t` output. Post: `GHC.exprType` + pretty-print.
2. `ghc_info` — `Tool.Info` — today it parses `:i` output. Post: `GHC.lookupName` + `tyThingToHsDecl` or similar for the decl, `GHC.lookupInstances` for the instances.
3. `ghc_complete` — `Tool.Complete` — today it calls `:complete`. Post: `GHC.getNamesInScope` + prefix filter.
4. `ghc_doc` — `Tool.Doc` — today it parses `:doc`. Post: `GHC.getDocs` (API available since GHC 8.6+).
5. `ghc_browse` — `Tool.Browse` — today it calls `:browse`. Post: `GHC.getModuleInfo` + `modInfoExports` + map to HsDecl.
6. `ghc_goto` — `Tool.Goto` — today it parses the "Defined at" marker. Post: `GHC.lookupName` + structured `nameSrcSpan`.

**Migration pattern per tool**:
1. Keep the tool's JSON schema (zero breaking change)
2. In the handler, replace the Session call with a GhcSession one
3. Call the corresponding GHC API function
4. Build the JSON response from the GHC structure
5. The existing scenarios must stay green (our oracles validate the response shape + content, not HOW it was produced)

**API cheatsheet per tool**:
- `exprType :: TcRnExprMode -> String -> Ghc Type` (use `TM_Inst` to show it the way `:t` would)
- `lookupName :: Name -> Ghc (Maybe TyThing)` + `nameSrcSpan :: Name -> SrcSpan`
- `getNamesInScope :: Ghc [Name]`
- `getDocs :: Name -> Ghc (Either GetDocsFailure (Maybe HsDocString, Map Int HsDocString))`
- `getModuleInfo :: Module -> Ghc (Maybe ModuleInfo)` + `modInfoExports :: ModuleInfo -> [Name]`

**Success criteria**:
- The 6 migrated tools pass their existing e2e scenarios
- The `FlowExploratory` scenarios (covering 5/6 of these) stay 100% green
- Benchmark: the cold start of one of these tools goes from ~5-8s (cabal repl boot) to ~1s

**Estimate**: 4-5h. The first tool (type) takes longer because you are learning; the others follow the same pattern.

### Phase 3 — Migrate `load` + `check_module` + `check_project` + `hole` (1 session, 5-6h)

**Goal**: port the 4 tools that write to the HscEnv (they load modules).

**Tools to migrate**:
1. `ghc_load` — `Tool.Load` — today it calls `:l`. Post: `GHC.setTargets` + `GHC.load`. The structured output comes from `GHC.guessTarget` + errors captured via `logAction` in the DynFlags.
2. `ghc_check_module` — `Tool.CheckModule` — today it does a double `:l` (strict + deferred). Post: `load` with different DynFlags.
3. `ghc_check_project` — `Tool.CheckProject` — today it iterates over exposed-modules. Post: a single `load LoadAllTargets` that compiles everything.
4. `ghc_hole` — `Tool.Hole` — today it uses `-fdefer-typed-holes` + parses warnings. Post: the flag + collecting typed diagnostics.

**Technical key**: set a custom `LogAction` in the DynFlags to **capture the diagnostics** in a list instead of letting them go to stderr:
```haskell
collectDiagnostics :: IORef [Diagnostic] -> LogAction
collectDiagnostics ref dflags _ sev srcSpan msg =
  modifyIORef' ref (Diagnostic { dSpan = srcSpan, dSeverity = sev, dMsg = msg } :)
```

**Success criteria**:
- The `FlowTypeBreakage`, `FlowTypedHoles`, `FlowQualityGates` scenarios 100% green
- Check project goes from ~6-8s (iterating with ghci) to <1s (a single parallel load via `-j`)

> **Status as of master @ a749f35**: Phases 0-3 closed + Phase 6
> partial. Scorecard:
>
> | Tool                 | Phase | Backend                                   |
> |----------------------|-------|-------------------------------------------|
> | ghc_type            | 2     | GHC API (exprType)                         |
> | ghc_info            | 2     | GHC API (parseName + getInfo)              |
> | ghc_complete        | 2     | GHC API (getNamesInScope)                  |
> | ghc_doc             | 2     | GHC API (getDocs)                          |
> | ghc_browse          | 2     | GHC API (getModuleInfo)                    |
> | ghc_goto            | 2     | GHC API (nameSrcSpan)                      |
> | ghc_imports         | 6     | GHC API (getContext)                       |
> | ghc_load            | 3     | Hybrid — legacy load, GhcSession invalidate |
> | ghc_hole            | 3     | Hybrid — legacy load, GhcSession invalidate |
> | ghc_check_module    | 3     | Hybrid — legacy load, GhcSession invalidate |
> | ghc_check_project   | 3     | Hybrid — legacy load, GhcSession invalidate |
> | ghc_refactor        | 6     | Hybrid — legacy verify, GhcSession invalidate |
> | ghc_add_import, ghc_add_modules, ghc_remove_modules, ghc_apply_exports, ghc_create_project, ghc_deps, ghc_fix_warning, ghc_format | — | File-mutation tools: dispatch now invalidates GhcSession cache so Phase-2 reads re-scan on next access |
> | ghc_eval            | 4     | Legacy (in-process HValue/coerce deferred) |
> | ghc_quickcheck      | 5     | Legacy (QC dual-path — intentional)        |
> | ghc_regression      | 5     | Legacy (dual-path)                         |
> | ghc_determinism     | 5     | Legacy (dual-path)                         |
> | ghc_arbitrary       | 6     | Legacy (parses :i output; works fine)      |
> | ghc_suggest         | 6     | Legacy (parses :i output; works fine)      |
>
> **Net**: 7 tools fully in-process, 12 hybrid (legacy authoritative +
> GhcSession cache sync), 6 still pure-legacy. 233/233 e2e green. The
> architecture is ready for true Phase 7 cleanup once Phase 4 (eval) and
> the Arbitrary/Suggest parser-migrations land.

## Status update post-Phase-4 + Phase-7-step-1 (master @ 05a69a0)

- **Phase 4 landed** — `ghc_eval` now runs in-process via
  `compileExpr` + `unsafeCoerce` when the expression wraps cleanly in
  `show`; falls back to the legacy subprocess ghci for IO /
  unshowable types. Lazy-Session shim means pure-eval workloads never
  boot `cabal repl`. Measured 5.5× speedup (3059 ms → 553 ms). ~500 ms
  residual is bytecode compilation inherent to `compileExpr`, not
  HscEnv boot — see `docs/bench-cold-start.md`.

- **Phase 7 parallel infrastructure landed, default still sequential** —
  `HASKELL_FLOWS_E2E_PARALLEL=N` opt-in is wired with fast/slow bucketing
  in `test-e2e/Main.hs` (a749f35 / a0aa80b). N≥2 still fails because
  many scenarios drive `ghc_load`/`ghc_refactor`/`ghc_check_module`
  which route through the legacy `Session`'s `cabal repl`. Fully
  unblocking parallel needs those tools to stop booting a per-scenario
  `cabal repl`.

### Two concrete blockers for further migration

1. **Making `ghc_load` / `check_module` primary in-process**:
   attempted in this session, but reverted. Root cause: test-suite /
   benchmark / example targets depend on packages (QuickCheck, etc.)
   that the legacy `cabal repl --build-depends QuickCheck` arranges
   via cabal. GhcSession's auto-load knows only the library's
   implicit `base` + `ghc-paths` — it can't compile `test/Spec.hs`
   that imports `Test.QuickCheck`. Unblocking requires
   cabal-aware package resolution in GhcSession (the hie-bios-style
   path the plan originally targeted and abandoned due to GHC 9.12
   + cabal 3.14 incompatibility with hie-bios 0.14/0.15).

2. **Arbitrary / Suggest migrations**: each is 400+ LOC of parsers
   tuned to GHCi's `:i` textual output. Structurally migratable to
   GHC API (`parseName` + `getInfo` + TyCon introspection), but the
   gain is small (they already work on legacy) and the rewrite is
   substantial. Deferred as low-ROI.

### What the current architecture delivers

- **80× speedup** on the 7 fully-in-process read-only tools (36–43 ms
  cold-start vs 3000 ms legacy).
- **5.5× speedup** on `ghc_eval` pure path (553 ms vs 3059 ms).
- **Lazy Session boot** — pure-eval + Phase-2 workloads never spawn
  `cabal repl` at all. Only QC / regression / determinism /
  IO-eval-fallback pay the legacy cost.
- **233/233 e2e green** on master.
- **Invalidation wiring** covers every file-mutation tool so
  Phase-2 reads stay consistent with on-disk state.

What's NOT yet delivered: parallel e2e default, HscEnv-scoped
parallelism for concurrent tool calls from one agent. Both require
breaking the last scenarios off `cabal repl`, which is gated on
cabal-aware package resolution for test-suites.

### Phase 4 — Migrate `eval` (1 session, 5-8h, the most complex one)

**Goal**: an in-process evaluator for `ghc_eval`.

**Complexity**: evaluating an expression requires (a) type-checking it, (b) compiling it to bytecode, (c) running it in the runtime linker. The GHC API exposes this, but with ceremony:
```haskell
-- Pseudo-code
evalExpr :: GhcSession -> String -> IO (Either Error String)
evalExpr sess expr = withGhcSession sess $ do
  hv <- compileExpr expr          -- HValue
  -- Coerce and print
  result <- liftIO (unsafeCoerce hv :: IO ())  -- or similar
  ...
```

**Known problems** (mitigations):
- **TH**: `compileExpr` with TH requires `-fexternal-interpreter`. Add it to the default DynFlags.
- **Print**: `compileExpr` returns the value, but we want to see its `show`. Wrap the expression: `"show (" ++ userExpr ++ ")"`.
- **IO actions**: if the user evaluates `print (1+1)`, the IO runs — but the output goes to the MCP server's `stdout` and does not come back. Solution: redirect stdout to a temporary buffer `Handle` (`withRedirectedStdout`).

**Success criteria**:
- `FlowSessionRobustness` 100% green (undefined, div 0, head [], error, pattern match — all must be caught in-process)
- `FlowExprEvaluatorDogfood` 100% green (exhaustive eval flow)
- A new scenario verifying that IO output is captured correctly

### Phase 5 — QuickCheck / Regression / Determinism: dual path (1 session, 4-5h)

**Goal**: these 3 tools keep using the `ghci` subprocess because runtime execution + randomization is impractical in-process. The server holds **both** sessions: GhcSession for the 22 tools, Session (legacy) only for these 3.

**Pattern**:
```haskell
handleQuickCheck :: Server -> ... -> IO ToolResult
handleQuickCheck srv args = do
  sess <- getOrStartSession srv  -- legacy ghci subprocess
  -- Uses the current runProperty code unchanged
  ...
```

**Optimization**: start the ghci subprocess lazily. Most LLM agent sessions **never** call quickcheck. If it is not called, it is not spawned. The 5-8s cold-start is only paid by whoever uses these 3 tools.

**Success criteria**:
- `FlowMutation`, `FlowPropertyLifecycle`, `FlowPropertyStoreRace` 100% green
- The 22 non-QC tools are independent of the ghci subprocess (they may or may not bring it up)

### Phase 6 — Migrate the remaining tools (1 session, 3-4h)

**Tools still legacy** on arrival here: `ghc_arbitrary`, `ghc_suggest`, `ghc_imports`, `ghc_apply_exports`, `ghc_add_import`, `ghc_refactor`, `ghc_fix_warning`, `ghc_add_modules`, `ghc_remove_modules`.

Most are compile-verify (reuse the migrated `load`). Only `refactor` has extra complexity because of the snapshot-restore, but the "verify" step is compile-only → it uses the new load.

**Success criteria**:
- All scenarios green
- `srvSession` legacy is **only spawned** when the LLM calls ghc_quickcheck/regression/determinism

### Phase 7 — Cleanup + parallel default (1 session, 3-4h)

**Goal**: remove dead code + enable true parallelism.

**Changes**:
1. `HaskellFlows.Ghci.Session` → rename to `HaskellFlows.Ghci.LegacySession`. Used only by 3 tools.
2. Remove `sessionCabalArgs`, `withCabalSpawnLock`, `inProcessCabalLock`. No more contention.
3. `Mcp.Server`: `srvSession` becomes `srvLegacySession`; `srvGhcSession` is the primary one.
4. `test-e2e/Main.hs`: default `HASKELL_FLOWS_E2E_PARALLEL = min 4 getNumCapabilities`.
5. Delete `docs/TODO-parallel-e2e.md` (obsolete — this plan replaced it).
6. Update `docs/testing.md`: the parallel section is no longer "deferred".

**Success criteria**:
- `HASKELL_FLOWS_E2E_PARALLEL=4` runs 10× in a row without flakes (10/10)
- CI wall time: <80s
- HLint clean, CI clean

### Phase 8 — Features enabled by the rewrite (multiple sessions, optional)

Once the base is done, the 7 benefits become realizable:
- **Benefit 2** (structured errors): expose the typed `Diagnostic` directly in the tools' JSON response instead of parsed text. Changes in the internal parsers.
- **Benefit 3** (parallel tool calls): expose in the protocol that N concurrent GhcSessions are OK; the LLM agent can parallelize calls.
- **Benefit 4** (incremental reload): `GHC.load` already does incremental by default — just document it.
- **Benefit 5** (multi-session): a new `ghc_session new/switch/list` tool to manage multiple sessions. A UX feature.
- **Benefit 6** (precise introspection): update the JSON schemas of `ghc_info`/`ghc_type` to expose structured fields (packageName, moduleName, definedAt, etc.).

These phases are optional — the base refactor (Phases 0-7) already gives benefits 1/3/4/7 with no further work.

## Implementation references

- **haskell-language-server** — the canonical model:
  - `Development.IDE.Core.Shake` — how they keep a `ShakeSession` with an HscEnv
  - `Development.IDE.Core.Compile` — how they call `load` + capture diagnostics
  - `Development.IDE.Plugin.Completions.Logic` — an example of using `getNamesInScope`
- **ghcid** — `Language.Haskell.Ghcid` (simpler; it uses a ghci subprocess but with a reuse pattern).
- **doctest** — `Test.DocTest.Internal.Interpreter` — shows how to spawn a ghci-in-a-loop.
- **ghc-lib** — if we eventually want to decouple from the user's installed GHC.

## Essential API cheatsheet

```haskell
-- Boot
runGhc :: Maybe FilePath -> Ghc a -> IO a
getSessionDynFlags :: Ghc DynFlags
setSessionDynFlags :: DynFlags -> Ghc [PreloadUnitId]

-- Targets
guessTarget :: String -> Maybe UnitId -> Maybe Phase -> Ghc Target
setTargets  :: [Target] -> Ghc ()
load        :: LoadHowMuch -> Ghc SuccessFlag

-- Queries
exprType      :: TcRnExprMode -> String -> Ghc Type
lookupName    :: Name -> Ghc (Maybe TyThing)
getNamesInScope :: Ghc [Name]
getModuleInfo :: Module -> Ghc (Maybe ModuleInfo)
getDocs       :: Name -> Ghc (Either GetDocsFailure (Maybe HsDocString, ...))

-- Evaluation
compileExpr   :: String -> Ghc HValue
compileParsedExpr :: LHsExpr GhcPs -> Ghc ForeignHValue

-- Diagnostics
type LogAction = DynFlags -> WarnReason -> Severity -> SrcSpan -> SDoc -> IO ()
-- Set log_action = collectDiagnostics ref dflags
```

## Global acceptance criteria (the whole plan)

At the end of Phase 7:
- [ ] `cabal test haskell-flows-mcp-e2e` green (≥233 checks)
- [ ] `HASKELL_FLOWS_E2E_PARALLEL=4` 10× in a row green
- [ ] Serial cold start of a tool: <1s (vs 5-8s today)
- [ ] `scripts/ci-local.sh --fast` green
- [ ] HLint clean
- [ ] GitHub CI green on both OSes (Ubuntu + macOS)
- [ ] `srvGhcSession` is the primary; `srvLegacySession` only for QC/Regression/Determinism
- [ ] Before/after benchmarks documented in the closing commit

## Global estimate

| Phase | Time | Deliverable |
|---|---|---|
| 0 — Spike | 1-2h | Working spike branch |
| 1 — GhcSession infra | 3-4h | Commit 1 |
| 2 — 6 simple tools | 4-5h | Commit 2 |
| 3 — load/check/hole | 5-6h | Commit 3 |
| 4 — eval | 5-8h | Commit 4 |
| 5 — QC dual path | 4-5h | Commit 5 |
| 6 — remaining tools | 3-4h | Commit 6 |
| 7 — cleanup + parallel | 3-4h | Commit 7 |

**Total**: ~30-40h = **5-7 sessions** of 4-6h each. Feasible in 1-2 months part-time.

Every phase leaves master green and committable. If something goes wrong in Phase N+1, `git revert` to Phase N.

## Relevant history (context from previous sessions, read only if it helps)

The repo already had partial parallelism attempts:
- We tried hie-bios + a ghci subprocess (documented in `docs/TODO-parallel-e2e.md`, now obsolete). The spike failed — hie-bios 0.14/0.15 has parse errors on our GHC 9.12 + cabal 3.12 combo. The `.md` stays as history; this plan replaces it.
- `withCabalSpawnLock` + init-timeout bumps: patches to palliate contention without resolving it. They go away in Phase 7.
- `HASKELL_FLOWS_E2E_SKIP_SLOW=1`: the current flag for a 127s dev loop. It stays useful even post-rewrite (some scenarios are inherently slow, e.g. coverage).
- 4 real bugs fixed in previous sessions (A/D/G/H, see master's git log). **Preserving that behavior** in the new architecture is part of the Phase 2+ criteria.

## Known pitfalls

- **Package db**: the GHC API needs to know which packages are available. Call `initUnits` after setSessionDynFlags. For our scaffolds with QuickCheck, make sure `-package QuickCheck` is in the flags (or install it into the user env once).
- **TemplateHaskell on macOS arm64**: `-fexternal-interpreter` is mandatory. Add it to the default DynFlags.
- **Log spam**: the default LogAction prints to stderr. Always set a custom one that captures into a ref.
- **HscEnv mutation**: `load` and `setTargets` mutate the HscEnv. Always read from `gsEnvRef` at the start of withGhcSession and write at the end.
- **Thread safety**: the GHC API is NOT thread-safe within one HscEnv. An `MVar ()` around it guarantees one-call-at-a-time per session. Multiple sessions can run in parallel.
