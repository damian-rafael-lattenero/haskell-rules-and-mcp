# F1 — IdeSession adapter + HASKELL_FLOWS_BACKEND flag (2026-10-02)

Status: **DONE** — master green, the ghcide backend serving 3 tools over
the full MCP protocol, the default backend untouched.

## What was built

| Piece | File | Note |
|---|---|---|
| Embedded ghcide session | `src/HaskellFlows/Ghc/IdeSession.hs` | boot via a forked `defaultMain` + blocking `Custom (IdeCommand …)`; `GhcSessionDeps` for eval/type; `evalGhcEnv` runner; structured diagnostics by severity |
| `hie.yaml` generator | same module (`hieYamlFromCabal`, `ensureHieYaml`) | two-pass parse of the lib/test-suite stanzas; written at boot when missing (F0: without it the cradle degrades to base-only) |
| Strangler router | `src/HaskellFlows/Tool/IdeBacked.hs` | `routeIde` serves `ghc_check_module` / `ghc_eval` / `ghc_type` when the flag is on; everything else falls through to the legacy handler |
| Backend flag | `Mcp/Server.hs` | `srvBackend` + `srvIdeSession` (singleton MVar, same shape as `srvGhcSession`); `HASKELL_FLOWS_BACKEND=ghcide\|ghcapi` (default ghcapi) |
| Tests | `test/Spec.hs` | 3 unit tests of the generator (render lib+test, dir defaults, reject without name) |

## Protocol smoke (FIFO harness against playground/hm-opencode)

| Call | Result | Time |
|---|---|---|
| `ghc_eval 1+2*3` (cold, includes boot+hie.yaml+cradle) | `ok, output=7, backend=ghcide` | **3.1s** (legacy cold: 592s) |
| `ghc_type map (+1) [1,2,3]` | `ok, forall {b}. Num b => [b]` | 0.56s |
| `ghc_check_module src/Hm/Parser.hs` | `ok, No type errors` | ~0.5s |
| `ghc_check_module src/Hm/Broken.hs` (broken, ephemeral) | `failed, compile_error, 1 error(s) — ghcide backend` | ~0.5s |
| `ghc_eval foldr (+) 0 [1..100]` (warm) | `ok, 5050` | 0.54s |
| Default backend (no flag), same eval | `ok, 7`, no backend field | ✓ untouched |

Full suite: **PASS** (700+ tests, default backend).

## New findings (for the audit and F2+)

1. **F28 — ghcide hijacks stdout**: `defaultMain` (even with `Custom`)
   redirects the process stdout to stderr (it reserves fd 1 for the LSP
   it believes it owns). The MCP's stdio transport dies silently: every
   post-boot response lands on stderr and the client sees timeouts.
   **Fix applied**: `dup stdOutput` before the fork + a `dupTo` restore
   after the IdeState handoff. If ghcide ever touched fd 1 again at
   runtime (not observed), the fix would be to give it
   `argsHandleIn/argsHandleOut` pointing at /dev/null — documented as
   plan B.
2. **F29 — the hie.yaml generator is critical and fragile**: a yaml with
   malformed paths/components degrades to "could not resolve GHC
   session" WITHOUT a diagnostic saying why (the real error only shows on
   the server's stderr). The handler should tell cradle-resolution
   failures apart from other failures and return the cradle text in the
   envelope. (F3: add it to the suggestion check.)
3. The ghcide `ghc_check_module` handler answers `ok / No type errors`
   for nonexistent files too (TypeCheck of a non-file produces no
   diagnostics). Legacy validates existence — parity pending (F2).

## Explicit debt handed to F2+

- Concurrent transport (F13/F15 is still alive — it was not F1's scope).
- ghcide `ghc_eval`: no sanitize, no expr stdout capture, no IO fallback.
  Anchor always src/ (lib component). The test-component differential
  (QuickCheck visible) arrives with F3 (property pipeline).
- `routeIde` does not cover `ghc_load` — the rest of the tools still hit
  ApiSession under the flag (document: do NOT mix `ghc_load`+`ghc_eval`
  in the same session with the flag on, until F2).

## How to reproduce the smoke

```bash
cabal install exe:haskell-flows-mcp --installdir=$HOME/.local/bin \
  --install-method=copy --overwrite-policy=always
HASKELL_FLOWS_BACKEND=ghcide HASKELL_PROJECT_DIR=<project> \
  ~/.local/bin/haskell-flows-mcp
# → initialize; tools/call ghc_eval {"expression":"1 + 2 * 3"}
#   → {"status":"ok","result":{"output":"7","backend":"ghcide"}}
```
