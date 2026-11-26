# F2 — Concurrent transport + watchdog + warmup (2026-10-02)

Status: **DONE** — zombie F13/15 dead, honest eval budget, full suite PASS.

## What changed (`Mcp/Transport.hs`, rewritten)

1. **Concurrent dispatch**: the reader thread only reads. Every request
   runs on a worker (pool bounded by
   `HASKELL_FLOWS_MAX_CONCURRENT_CALLS`, default 4, QSem). A wedged
   handler no longer blocks the reader or the other requests. Responses
   may arrive out of order — the JSON-RPC ids carry the correlation.
2. **Deliver-once gate + watchdog**: per request, one MVar gate; the
   worker and the watchdog race to close it — exactly ONE response
   reaches the wire, the other is discarded (logged). The watchdog fires
   at `outerToolCeiling + 5s` and delivers a JSON-RPC timeout error: it
   covers handlers stuck in non-interruptible sections where
   `System.Timeout` cannot fire.
3. **Background warmup**: with `HASKELL_FLOWS_BACKEND=ghcide`, the
   IdeState boots at startup (log "warmup: ghcide session ready").
   `HASKELL_FLOWS_WARMUP=0` turns it off.
4. **Handler exceptions → JSON-RPC internal error response**
   (before: swallowed to stderr = eternal silence for the client).

Companion fixes:
- `IdeBacked.withIdeSession` now runs the handler OUTSIDE the boot MVar
  (before: a slow call held the lock and serialized every ghcide call).
- **F30 — laziness vs budget**: `compileExpr` returns the String as a
  thunk; `last [1..]` only ran when the envelope was serialized, OUTSIDE
  the 30s timeout. Fix: `evaluate (length s)` inside the window.
  Verified: structured timeout **inner_timeout at 31.3s**, and the error
  is no longer reported as `compile_error`.
- `Server` is now exported as `Server (..)` (it was abstract; the
  transport is a trusted internal consumer).

## Smoke (FIFO harness, ghcide backend)

| Scenario | Result |
|---|---|
| Warmup at startup | "warmup: booting…" → "ready" on stderr before the 1st call |
| Parallel blast (3 evals without waiting for a reply) | 3/3 answered (42, 3, 42) — impossible on the sequential transport |
| `ghc_eval "last [1..]"` (F13 regression) | `failed, inner_timeout` at 31.3s |
| Eval after the infinite one | `ok, 54` — **the server survives** (before: total zombie) |

Suite: PASS (700+ tests + 2 new F2 ones: deliverOnce first-wins,
deliverOnce runs-winner-action).

## Debt for F3+

- Watchdog not verified end-to-end (it needs a real non-interruptible
  hang; its coverage is the unit-test gate + the logic shared with
  deliverOnce).
- Warmup boots the IdeState but NOT the first `GhcSessionDeps`
  (cradle+component): the first eval on a warm session pays ~4.6s.
  Component warmup: F3.
- Responses may arrive out of order: MCP hosts tolerate that by spec;
  a note for F6's compatibility doc.
- `show (expr)` wrapper: IO exprs are still not supported on the ghcide
  backend (F3, together with the stdout capture).
