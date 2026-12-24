---
name: rex-doorbell
description: "Arms, lists, and cancels native Rex pane attention doorbells in Cursor Agent using rex-doorbell-watch and Cursor's native background shell wakeup. Use whenever launching or watching long-running work in a Rex pane from Cursor Agent."
---

# Rex Doorbell (Cursor Agent)

Native Rex Lua events report **pane attention**, not task completion. In Cursor Agent, `rex-doorbell-watch` wraps the shared `rex-doorbell` core (`~/dotfiles/amp/plugins/rex-doorbell/{core.ts,listen.lua}`) and wakes this idle session natively via Cursor's background shell completion (`backgroundWorkRegistry`) — no polling, no PTY injection, no retry or reconnect, and no approvals granted.

Read `~/dotfiles/amp/plugins/rex-doorbell/README.md` for the full contract.

## Arm a pane (before sending work or follow-up)

Run `rex-doorbell-watch arm` with the `Shell` tool and `block_until_ms: 2000` (so it subscribes and prints the `armed` JSON line before Cursor moves it to the background):

- `command`: `rex-doorbell-watch arm <session:UUID> <block:UUID> [timeoutSeconds]` (default 86400s / 24h; range 1..604800)
- `block_until_ms`: `2000`
- `description`: `Rex doorbell: <session:UUID> / <block:UUID>`

Handle the `Shell` result before dispatching work to the pane:

1. **Backgrounded with `{"state":"armed", ...}`** in `Output collected before backgrounding:`:
   - Save the numeric `shell_id` (for `cancel` if needed).
   - If `baselineState` is `done`, `error`, `blocked`, or `idle`, inspect the pane (`rex capture`) before waiting — the work may already be finished.
   - Otherwise send the task or Enter to the pane, then **end your turn** without polling.
2. **Backgrounded with empty initial output** (slow attach):
   - Call `cursor::AwaitShell(shell_id, pattern: '"state":"(armed|existing|unarmed)"', block_until_ms: 10000)` (or `Read` the capture file once) and verify `armed` before sending work.
3. **Completed immediately with `{"state":"armed","reused":true,"alreadyArmed":true,...}`**:
   - This session already has a live armed watcher for that pane (no duplicate background shell was created). Remember it watches the next attention event, which may belong to an earlier turn.
4. **Completed immediately with `{"state":"existing","reason":"child_exited",...}`**:
   - The pane's root already exited. Inspect the pane (`rex capture`); no background watcher is running.
5. **Failed (`{"state":"unarmed",...}` or non-zero exit)**:
   - No coverage. Do not retry in a loop or invent polling; report the uncovered pane to the user.

## Handle a wake turn

When the watched pane's root reports `done`/`error`/`blocked`, goes `idle` after `working`, exits, closes, loses coverage, or hits its deadline, `rex-doorbell-watch` prints the `Rex doorbell: <reason>...` message and exits `0`, waking Cursor with a background shell completion (`kind: shell`, `title: Rex doorbell: ...`, `output_path`).

1. Call `Read` on `output_path` to read the wake payload.
   - Call `AckNotification({})` **only** when the output ends with `{"state":"cancelled","selfCancelled":true,...}` (a cancel this session itself initiated whose wake was not suppressed).
   - If `selfCancelled` is `false` (for example `"takeover":true` from another sitting's `cancel --takeover`, or an unexpected signal `coverage_lost`), do **not** acknowledge silently: treat it as a coverage-loss / takeover notice and inspect or report the pane!
2. Inspect the worker pane's actual state and results (`rex capture` / artifacts) — attention is not proof of task completion.
3. If work remains (for example after `timeout` or `coverage_lost`), arm the pane again explicitly before ending the turn.

## List live registrations

```sh
rex-doorbell-watch list          # live watchers owned by this Cursor session
rex-doorbell-watch list --all    # all live Cursor watchers on this machine
```

`list` prunes confirmed-dead PID records automatically and preserves records whose liveness is `unknown` without deleting them. This is not a worker-completion check.

## Cancel a registration

Stop only the listener (never the worker), then mark its background shell observed so no stale wake fires:

1. Run `rex-doorbell-watch cancel <session:UUID> <block:UUID>` via `Shell`.
2. Call `cursor::AwaitShell(shell_id, block_until_ms: 0)` on the saved `shell_id` to suppress any stale completion notification.

Exiting Cursor (`/exit` or Ctrl-C) kills its background shell process groups and stops all `listen.lua` processes cleanly.
