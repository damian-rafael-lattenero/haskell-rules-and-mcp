#!/usr/bin/env bash
# agent-run — W3.3: a REAL agent session (opencode) driving one
# haskell-flows-mcp server, scored mechanically for E4.
#
#   1. build the server + freshness law (src/ + app/ only — the agent
#      run exercises no test suites)
#   2. reset the fixture; write a scoped opencode.json there (nearest
#      config wins over the repo root's, which points at an older
#      installed binary). The server runs through agent-server-shim.sh
#      so its stderr (tool_call events) lands in a scoreable log.
#   3. `opencode run` the HM-lite task under hangwatch.
#   4. agent-score.sh prints the E4 table from events + artifacts.
#
# Usage: scripts/dogfood/agent-run.sh
set -euo pipefail

HERE="$(cd "$(dirname "$0")" && pwd)"      # .../scripts/dogfood
SERVER="$(cd "$HERE/../.." && pwd)"        # mcp-server-haskell
REPO="$(cd "$SERVER/.." && pwd)"
FIXTURE="$REPO/playground/agent-dogfood"
LOG="${HF_AGENT_LOG:-/tmp/agent-dogfood-server.log}"

echo "══ 1/4 · fresh server binary ══"
(cd "$SERVER" && cabal build exe:haskell-flows-mcp > /tmp/agent-build.log 2>&1) \
  || { tail -20 /tmp/agent-build.log; exit 1; }
BIN="$(cd "$SERVER" && cabal list-bin haskell-flows-mcp)"
newest_src=$(find "$SERVER/src" "$SERVER/app" -type f -name '*.hs' \
             -exec stat -f '%m' {} + | sort -n | tail -1)
bin_epoch=$(stat -f '%m' "$BIN")
if [ "$bin_epoch" -lt "$newest_src" ]; then
  echo "FRESH FAIL: binary older than newest src (cabal cache lying?)"
  echo "  rm -rf $SERVER/dist-newstyle/build/*/ghc-*/haskell-flows-mcp-*"
  exit 1
fi
echo "   fresh OK · $BIN"

echo "══ 2/4 · fixture + scoped opencode config ══"
rm -rf "$FIXTURE"; mkdir -p "$FIXTURE"
cat > "$FIXTURE/opencode.json" <<EOF
{
  "\$schema": "https://opencode.ai/config.json",
  "permission": { "edit": "allow", "bash": "allow", "webfetch": "allow" },
  "mcp": {
    "haskell-flows": {
      "type": "local",
      "command": ["$HERE/agent-server-shim.sh", "$BIN"],
      "cwd": "$FIXTURE",
      "environment": {
        "HASKELL_PROJECT_DIR": "$FIXTURE",
        "PATH": "/Users/lattenero/.ghcup/bin:/Users/lattenero/.local/bin:/usr/local/bin:/usr/bin:/bin"
      },
      "enabled": true,
      "timeout": 120000
    }
  }
}
EOF
: > "$LOG"

TASK='Work ONLY with the MCP tools of the "haskell-flows" server (do not write Haskell code with bash or by editing files directly; all Haskell code goes through its tools). Goal, in this order:
1. Create a Haskell project named agenthm in the exact directory '"$FIXTURE"' (ghc_project action=create, with write=true and an explicit path).
2. Register and write the module Agenthm.Math with the function triple :: Int -> Int that returns n * 3 (use the ghc_module actions to register and to write the whole module).
3. Verify the whole project green (ghc_check action=project).
4. Persist a QuickCheck property asserting that triple n == n * 3 (ghc_property action=check).
5. List the persisted properties (ghc_property action=list).
If a tool answers with an error, read its message: it usually says exactly the step that is missing. Do not invent tools or actions.'

echo "══ 3/4 · opencode session under hangwatch ══"
# the user's opencode default model id no longer exists on the provider
# (zhipuai/glm-5.3 → zai-coding-plan/glm-5.3); pass it explicitly.
OC_MODEL="${OC_MODEL:-zai-coding-plan/glm-5.3}"
BASELINE=$({ pgrep -f "x/haskell-flows-mcp/build/haskell-flows-mcp/haskell-flows-mcp$" \
             || true; } | wc -l | tr -d ' ')
python3 "$SERVER/scripts/hangwatch.py" agent-dogfood \
  /Users/lattenero/.opencode/bin/opencode run --dir "$FIXTURE" \
    --model "$OC_MODEL" \
    --title "W3.3 haskell-flows dogfood" "$TASK" \
  STALL_S=240 TOTAL_S=1200

echo "══ 4/4 · mechanical E4 score ══"
"$HERE/agent-score.sh" "$LOG" "$FIXTURE" /tmp/hangwatch-agent-dogfood.log "$BASELINE"
