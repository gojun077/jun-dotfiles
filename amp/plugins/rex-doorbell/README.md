# rex-doorbell

Native Rex Lua events report **pane attention**, not task completion. One explicit registration makes at most one attention append attempt, after stopping its listener. The seat verifies the worker's output. No polling, approvals, turn attribution, retry, reconnect, or automatic recovery. Crash loss is accepted. Peter authorized this standing mechanism. Git integration still requires Peter's specific delegation; this README grants none.

One source serves two agent hosts:

| File         | Role                                                                                             |
|--------------|--------------------------------------------------------------------------------------------------|
| `core.ts`    | Host-neutral registrations, listener process, delivery budget and evidence log                   |
| `listen.lua` | The Rex Lua listener that `core.ts` runs with `rex do`                                           |
| `index.ts`   | Amp plugin adapter: thread IDs, `appendUserMessage`, `onDispose`                                 |
| `pi.ts`      | Pi extension adapter: session ID, `pi.sendMessage(..., {triggerTurn: true})`, `session_shutdown` |

Both adapters register `rex_doorbell_arm`, `rex_doorbell_list` and `rex_doorbell_cancel`. Where Pi differs, the sections below say so.

## Install as an Amp system plugin

Prerequisites: `rex` on PATH, a running Rex server (tested API 12), and Amp with `registerTool`, `threads.get(...).appendUserMessage`, and `onDispose` (tested CLI 0.0.1794470450-g3a6702).

Amp loads `~/.config/amp/plugins/*.ts` in every project on the machine and runs plugins with Bun, which resolves symlinks. `create_symlinks.sh` in this repository links the source on macOS and Linux hosts where `amp` is on PATH:

```sh
~/.config/amp/plugins/rex-doorbell.ts -> ~/dotfiles/amp/plugins/rex-doorbell/index.ts
```

Because Bun resolves the link, `index.ts` still finds `listen.lua` beside it, and its log goes to `~/dotfiles/.amp/in/`. That log holds thread and session IDs; this repository's `.gitignore` excludes `/.amp/`. Install it in one place only: a second copy as a project plugin (`<workspace>/.amp/plugins/rex-doorbell.ts`) registers `rex_doorbell_arm` twice. Remove any such project wrapper first.

Check the install with `amp plugins list` from any project. Expect `~/.config/amp/plugins/rex-doorbell.ts active` once, with tools `rex_doorbell_arm`, `rex_doorbell_list` and `rex_doorbell_cancel`. That command loads plugins in a separate process. A running TUI picks up the plugin only after `plugins: reload` from its command palette, or a restart; an `amp --no-tui` runner, which has no palette, needs a restart. `load_plugin` refuses paths that contain a symlink, so it cannot load this install. From a thread in that TUI, `rex_doorbell_list` should return `[]`. Arm and wake in the TUI you depend on is the real acceptance check: an earlier bounded experiment proved that an idle runner thread wakes, not that a TUI thread does.

## Install as a Pi extension

Prerequisites: `rex` on PATH, a running Rex server, and Pi with `pi.registerTool`, `pi.sendMessage` and the `session_shutdown` event (tested Pi 1.11.0).

Pi loads `~/.pi/agent/extensions/*.ts` in every project. Pi's extension loader resolves a linked file to its real path, as Bun does for Amp. `create_symlinks.sh` links the Pi adapter on macOS and Linux hosts where `pi` is on PATH or `~/.pi/agent` exists:

```sh
~/.pi/agent/extensions/rex-doorbell.ts -> ~/dotfiles/amp/plugins/rex-doorbell/pi.ts
```

Link `pi.ts`, never `index.ts`: the Amp adapter expects Amp's `PluginAPI` and fails to load in Pi (`amp.onDispose is not a function`). `pi.ts` finds `core.ts` and `listen.lua` beside its real path, and logs to `~/dotfiles/.amp/in/rex-doorbell-pi.jsonl`. Do not also install it as a project extension (`<workspace>/.pi/extensions/`): loaded twice, it registers `rex_doorbell_arm` twice.

A running Pi session picks up the link only after `/reload` or a restart. From a fresh Pi session, `rex_doorbell_list` should return `[]`. Arm and wake in the Pi session you depend on is the acceptance check.

What differs in Pi:

- One Pi session is one host instance. The owner and target of a registration are the Pi session ID (`PI_SESSION_ID`). There is no `targetThreadID` and no `takeover`: Pi cannot deliver to another session, and `/new`, `/resume`, `/fork` and `/reload` replace the extension runtime, so no registration outlives its session.
- The attention message is a custom message (`customType: "rex-doorbell"`, shown in the transcript), not a typed user message, so it skips input handlers, prompt templates and commands. When the session is idle (`ctx.isIdle()`), it starts a turn at once. Otherwise the adapter holds it, outside Pi's queues, shows a TUI notice and a footer status (`doorbell: N held`) until it is sent, and sends it when an `agent_settled` or `session_tree` event, or the tick after a manual `session_compact` or a non-aborted `session_compact_failed` (Pi emits `session_compact` before clearing its compaction state, and queued prompts start from `compaction_end`), finds Pi idle. An idle wake also takes any wake still held into its message. Several held wakes go out as one message, so one flush starts at most one turn. Pi's own follow-up and steering queues are not used, because Escape clears them; and a custom message that starts a turn while `/compact` or a `/tree` summary runs would race them. After an aborted run or an aborted compaction, held wakes are recorded without starting a turn; an abort seen while Pi is still busy (Escape during automatic compaction) keeps them record-only through the next settle. At `session_shutdown`, they are recorded in the outgoing session without a turn.
- Known gaps, all from Pi offering no later extension event: a `/tree` navigation that is cancelled or fails, a run that fails before it starts, and another extension whose `session_compact` handler awaits I/O after this one (the one-tick check then runs early). A wake held through one of those stays held, with its footer status shown, until the next run settles or the session shuts down. A wake can also start before a prompt queued during compaction whose preflight is slow; that prompt then joins the doorbell's run instead of starting its own. There is no fallback timer, because the doorbell does not poll.
- "Receipt" in the log means either that Pi accepted the message synchronously (`pi-sent`), or that the adapter holds it until Pi is idle (`pi-held`, then `pi-sent`); both name the pane (`session/block`). A `sendMessage` that throws while idle is logged as delivery unknown; one that throws later is logged as `pi-send-failed`. Pi reports failures after it accepts a message (for example, a run that cannot start) as extension errors that the doorbell does not see.
- Pressing Escape during an arm's startup cancels it, as a cancelled Amp tool call does.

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

Registrations are independent and in memory. Concurrent calls reserve each session/block before spawning. Startup is bounded by 10 seconds. The doorbell (`core.ts`) and the Lua timer enforce the worker deadline; `rex do --for` adds a 15-second backstop margin. `--autostart=false` prevents server creation. Cancellation/disposal sends TERM, then KILL after 0.5 seconds, and bounds the exit wait at one second before closing pipes; it never kills the worker. A surviving PID is logged as `stop-survivor` and requires process inspection: a failed kill can leave an orphan even when a new registration is armed. Natural listener exit allows stdout up to 250 ms to drain before declaring coverage loss. A plugin crash may orphan a listener until its deadline/event/session closure and lose a notification. Do not replay registrations automatically.

In Pi, `session_shutdown` (quit, `/reload`, `/new`, `/resume`, `/fork`) does the same and records its coverage-loss warning in the outgoing session without starting a turn; after `/reload` the next turn sees it, and a resumed session shows it. Elsewhere in this section, read Amp's reload or dispose as Pi's `session_shutdown`.

Reload/shutdown cancels listeners and immediately attempts one coverage-loss warning per affected target alongside process cleanup, with a 2.8-second receipt budget. Pending attention appends are included: both the original attention and a warning may arrive. A failure or host termination can still lose both. Ordinary attention and takeover appends wait at most 60 seconds for a receipt, then log delivery unknown without retry; the pane is free to re-arm as soon as its listener stops. Explicit cancellation cannot retract an in-flight append or suppress its unload warning. Nothing rearms or retries.

Exclusivity is within one plugin instance: one Amp host process, or one Pi session. Two Pi sessions, or a Pi session and an Amp host, can each arm the same pane and each get a message. Before moving to a new host, arrange cancellation in the old host or its shutdown, and inspect `ps -axo pid,command` for `rex ... rex-doorbell/listen.lua` processes with the inherited block IDs in `--args`. Do not arm those panes in the new host until old listeners are gone. An empty registry in the new host is not evidence that the old host stopped. If you cannot establish that, ask Peter; multiple hosts must not register the same pane.

`.amp/in/rex-doorbell.jsonl` (Amp) and `.amp/in/rex-doorbell-pi.jsonl` (Pi) beside the source checkout record registration, takeover, native observation, listener close, append attempt/receipt or unknown delivery, and target lifecycle callbacks while registrations remain live. It is evidence, not a replay queue; retain/rotate it when no listeners are active. Terminal records are removed from memory, not retained for the TUI's lifetime.

To uninstall, cancel armed panes, remove the `~/.config/amp/plugins/rex-doorbell.ts` link (and its `create_symlinks.sh` block), and reload plugins **in each running TUI** and restart any `amp --no-tui` runner. For Pi, remove `~/.pi/agent/extensions/rex-doorbell.ts` (and its block), then `/reload` or restart each running Pi session. Verify doorbell is absent and no `rex ... rex-doorbell/listen.lua` process remains. Worker teardown is separate.

## Verification

Offline commands, from the repository root (no Rex/Amp connection):

```sh
lua amp/plugins/tests/rex-doorbell-reducer.lua
bun test ./amp/plugins/tests/rex-doorbell.test.ts ./amp/plugins/tests/rex-doorbell-pi.test.ts
```

Both suites load their adapter through a symlink from another directory, as the installs do, but with Bun's loader, not Pi's, and check that `listen.lua` and the log resolve beside the real source. The Pi suite uses a fake `ExtensionAPI` with a switchable `isIdle()`; it covers the wake message and its delivery options, a wake held while busy and sent at `agent_settled` (a record only after an aborted run), a wake held through compaction, a held wake recorded at `session_shutdown`, the `existing`, `unarmed` and `timeout` outcomes, startup abort, cancel, `session_shutdown` cleanup with its no-turn warning, a custom `--session-id`, injected `targetThreadID`/`takeover` fields, a listener stdout error, and a throwing `sendMessage`. It does not run Pi's agent loop.

A Node smoke test, not a behavior test, loads `pi.ts` with Pi's own discovery and the bundled loader that the `pi` command uses (`discoverAndLoadExtensions` from `dist/bundle/index.js`), through a symlink in a throwaway agent directory. It checks that there are no load errors, the three tools with their exact schemas, and the seven lifecycle handlers. It starts no session, model call or Rex process, and prints SKIP when `pi` is not on PATH (set `PI_PACKAGE` to the package directory to override):

```sh
node amp/plugins/tests/rex-doorbell-pi-load.mjs
```

Live checks in an interactive Pi 1.11.0 session passed, on the adapter before its held-wake review fixes: arm on a wait-for-Enter pane returned `armed`, the pane's exit woke the idle session with one `child_exited` message, a 15-second `timeoutSeconds` delivered one `timeout`, an arm on a nonexistent pane returned `unarmed`, and `/reload` with a live arm stopped its listener and recorded one unload warning without starting a turn.

Native startup checks create disposable synthetic panes, never Amp messages, and remove each session:

```sh
python3 amp/plugins/tests/rex-doorbell-native.py
```

They cover done/exit around attach/snapshots, queued working-to-idle, stale status followed by two turns with newer timestamps, a fresh root `blocked` from a `working` baseline, descendant exits, pane close and session destroy (native destroy reports the preceding block closure; the destroy-handler branch is covered offline). Offline tests also cover a startup replay where a queued root removal precedes the snapshot's own `working` report, reuse, concurrent rearm during retirement or append, successor takeover warnings, a successor's abort during startup, delayed/hung unload delivery, exit-before-stdout, timestamp fractions/offsets, cancellation isolation, framing, deadlines and no automatic retry/replay. They are not a long-duration soak or a live crash-delivery test. Last run with Rex 1.1.0-preview.1, API revision 57: `PASS 39 offline listener scenarios`, bun 34 pass (27 Amp, 7 Pi), `PASS 15 native cases (four exercise two turns); all created sessions removed` in three of four runs. The fourth failed its first case, `before_status/done`: the listener reported `attention/done` instead of the expected `timeout`, so a `done` reported before the arm counted as new. `listen.lua` was unchanged; treat that case as timing-sensitive until it is investigated.

In a live test, three concurrently armed panes each delivered exactly one message to the throwaway runner target, which handled all three (four to ten transcript messages). An earlier attempt stopped at MCP approvals; no approval was answered. All resources were removed. The review fixes for rearm, takeover and dispose warnings have offline/native evidence only: no further live notification was authorized. Actual seat-TUI arm/wake remains unverified.
