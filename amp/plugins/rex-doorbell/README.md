# rex-doorbell

Native Rex Lua events report **pane attention**, not task completion. One explicit registration makes at most one attention append attempt, after stopping its listener. The seat verifies the worker's output. No polling, approvals, turn attribution, retry, reconnect, or automatic recovery. Crash loss is accepted. Peter authorized this standing mechanism. Git integration still requires Peter's specific delegation; this README grants none.

## Install as an Amp system plugin

Prerequisites: `rex` on PATH, a running Rex server (tested API 12), and Amp with `registerTool`, `threads.get(...).appendUserMessage`, and `onDispose` (tested CLI 0.0.1794470450-g3a6702).

Amp loads `~/.config/amp/plugins/*.ts` in every project on the machine and runs plugins with Bun, which resolves symlinks. `create_symlinks.sh` in this repository links the source on macOS and Linux hosts where `amp` is on PATH:

```sh
~/.config/amp/plugins/rex-doorbell.ts -> ~/dotfiles/amp/plugins/rex-doorbell/index.ts
```

Because Bun resolves the link, `index.ts` still finds `listen.lua` beside it, and its log goes to `~/dotfiles/.amp/in/`. That log holds thread and session IDs; this repository's `.gitignore` excludes `/.amp/`. Install it in one place only: a second copy as a project plugin (`<workspace>/.amp/plugins/rex-doorbell.ts`) registers `rex_doorbell_arm` twice. Remove any such project wrapper first.

Check the install with `amp plugins list` from any project. Expect `~/.config/amp/plugins/rex-doorbell.ts active` once, with tools `rex_doorbell_arm`, `rex_doorbell_list` and `rex_doorbell_cancel`. That command loads plugins in a separate process. A running TUI picks up the plugin only after `plugins: reload` from its command palette, or a restart; an `amp --no-tui` runner, which has no palette, needs a restart. `load_plugin` refuses paths that contain a symlink, so it cannot load this install. From a thread in that TUI, `rex_doorbell_list` should return `[]`. Arm and wake in the TUI you depend on is the real acceptance check: an earlier bounded experiment proved that an idle runner thread wakes, not that a TUI thread does.

## Register dispatched workers

- Launch Cursor in a Rex pane with `REX_STATUS_TTY` set to that pane's TTY, so its status hooks report on the pane, and keep the full session/block IDs that `rex new --json` prints. For a manual `rex new -- ...` launch, export `REX_STATUS_TTY=$(tty)` in the pane before `exec cursor-agent`; do not add a controlling-TTY fallback. Without status hooks, only root exit/closure/deadline can signal; a Cursor approval dialog may emit no status.
- Amp workers report root status natively. One `rex events` trace of a real interactive `amp` pane, on one host, showed two things. On the first prompt submitted in a pane, Amp briefly reported root `idle` before `working`; a later prompt sent after `done` went straight to `working`. That `idle` precedes `working`, so a listener that has seen no `working` since its baseline ignores it. When the thread title changed, Amp reported a second `done` about four seconds after the first, with no new prompt. The listener counts any newer report as new, so that repeat can consume a watch armed right after a notice: if attention arrives before your follow-up has produced `working`, inspect the pane and re-arm.
- Call `rex_doorbell_arm({session, block})` **before sending a task or follow-up**, and wait for `armed`. It targets the calling thread, with a 24-hour deadline. `timeoutSeconds` accepts 1..604800 (seven days). Override `targetThreadID` only with authority to notify that thread.
- `armed` means attach and snapshots succeeded. Whenever `baselineState` is `done/error/blocked/idle`, inspect the pane before waiting, including an inherited pane you did not dispatch. The task may already be finished and no further event may arrive. The snapshot does not consume the watch; it is stale only relative to work you have yet to send. Only an already exited root returns `existing`, without an append. `unarmed` means no coverage.
- After **any notice**, including `timeout` or `coverage_lost`, or an `unarmed` result, inspect the worker's current state and results. If it is still working or has queued input, explicitly arm it again now, without waiting for another dispatch. If that arm fails, report the uncovered pane to Peter rather than looping, polling or inventing another wake mechanism. Cancel coverage when inspection establishes no work remains.
- A live duplicate waits for startup and returns `reused: true`; a fresh registration returns `reused: false`. Reuse watches the next attention event, which may belong to an earlier turn, not the follow-up. A different explicit timeout is rejected; cancel before changing it. An arm during retirement waits for bounded listener shutdown and reserves a fresh registration, even if the old append is unresolved. It does not replay that append. `starting` in `list` is not readiness. An event can consume coverage immediately after readiness, so inspect notices as well as the arm result.
- `rex_doorbell_list()` exposes live registrations in this host with owner/target/deadline, not pending delivery receipts. `rex_doorbell_cancel({session, block})` stops only an owned listener, without messaging or killing its worker. An append already dispatched cannot be retracted. Cancel before yielding or worker teardown.
- An appointed successor first inspects inherited workers and calls `list`. For a still-live inherited registration, call `arm({session, block, takeover: true})`: this changes owner/target to the caller without replacing the listener or resetting its deadline. Use `cancel({session, block, takeover: true})` to abandon one instead. Both require authority over the previous sitting's workers and attempt a one-line warning to the previous target. A retiring registration stops before a fresh arm; an old append keeps its original target and may still arrive. Inspect that target's delivery too. Takeover never replays missed events.

The listener accepts new root done/error/blocked, working-to-idle, root exit, pane/session closure, loss of coverage, or deadline. Bells, desktop notifications, foreground-process changes and records with child IDs do not count. This is not a provenance filter for bytes written to the root TTY. Tested Cursor 2026.11.11-b912975 headless `-p` runs emitted no project-hook status, including with `--workspace`; nevertheless unset `REX_STATUS_TTY` for nested headless runs so later Cursor versions cannot attribute their hook status to the parent. Other interactive descendants may differ. No exact-turn inference is promised. Unknown state is not proof that a worker is ready or that approval detection works.

## Lifecycle and evidence

Registrations are independent and in memory. Concurrent calls reserve each session/block before spawning. Startup is bounded by 10 seconds. Amp and the Lua timer enforce the worker deadline; `rex do --for` adds a 15-second backstop margin. `--autostart=false` prevents server creation. Cancellation/disposal sends TERM, then KILL after 0.5 seconds, and bounds the exit wait at one second before closing pipes; it never kills the worker. A surviving PID is logged as `stop-survivor` and requires process inspection: a failed kill can leave an orphan even when a new registration is armed. Natural listener exit allows stdout up to 250 ms to drain before declaring coverage loss. A plugin crash may orphan a listener until its deadline/event/session closure and lose a notification. Do not replay registrations automatically.

Reload/shutdown cancels listeners and immediately attempts one coverage-loss warning per affected target alongside process cleanup, with a 2.8-second receipt budget. Pending attention appends are included: both the original attention and a warning may arrive. A failure or host termination can still lose both. Ordinary attention and takeover appends wait at most 60 seconds for a receipt, then log delivery unknown without retry; the pane is free to re-arm as soon as its listener stops. Explicit cancellation cannot retract an in-flight append or suppress its unload warning. Nothing rearms or retries.

Exclusivity is within one plugin instance. Before moving to a new Amp host, arrange cancellation in the old host or its shutdown, and inspect `ps -axo pid,command` for `rex ... rex-doorbell/listen.lua` processes with the inherited block IDs in `--args`. Do not arm those panes in the new host until old listeners are gone. An empty registry in the new host is not evidence that the old host stopped. If you cannot establish that, ask Peter; multiple hosts must not register the same pane.

`.amp/in/rex-doorbell.jsonl` beside the source checkout records registration, takeover, native observation, listener close, append attempt/receipt or unknown delivery, and target lifecycle callbacks while registrations remain live. It is evidence, not a replay queue; retain/rotate it when no listeners are active. Terminal records are removed from memory, not retained for the TUI's lifetime.

To uninstall, cancel armed panes, remove the `~/.config/amp/plugins/rex-doorbell.ts` link (and its `create_symlinks.sh` block), and reload plugins **in each running TUI** and restart any `amp --no-tui` runner. Verify doorbell is absent and no `rex ... rex-doorbell/listen.lua` process remains. Worker teardown is separate.

## Verification

Offline commands, from the repository root (no Rex/Amp connection):

```sh
lua amp/plugins/tests/rex-doorbell-reducer.lua
bun test ./amp/plugins/tests/rex-doorbell.test.ts
```

Native startup checks create disposable synthetic panes, never Amp messages, and remove each session:

```sh
python3 amp/plugins/tests/rex-doorbell-native.py
```

They cover done/exit around attach/snapshots, queued working-to-idle, stale status followed by two turns with newer timestamps, a fresh root `blocked` from a `working` baseline, descendant exits, pane close and session destroy (native destroy reports the preceding block closure; the destroy-handler branch is covered offline). Offline tests also cover a startup replay where a queued root removal precedes the snapshot's own `working` report, reuse, concurrent rearm during retirement or append, successor takeover warnings, a successor's abort during startup, delayed/hung unload delivery, exit-before-stdout, timestamp fractions/offsets, cancellation isolation, framing, deadlines and no automatic retry/replay. They are not a long-duration soak or a live crash-delivery test. Last run with Rex 0.1.0-preview.19, API revision 14: `PASS 39 offline listener scenarios`, bun 27 pass, `PASS 15 native cases (four exercise two turns); all created sessions removed`.

In a live test, three concurrently armed panes each delivered exactly one message to the throwaway runner target, which handled all three (four to ten transcript messages). An earlier attempt stopped at MCP approvals; no approval was answered. All resources were removed. The review fixes for rearm, takeover and dispose warnings have offline/native evidence only: no further live notification was authorized. Actual seat-TUI arm/wake remains unverified.
