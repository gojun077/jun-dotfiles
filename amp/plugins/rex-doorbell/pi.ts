// Pi adapter for rex-doorbell. The shared logic lives in core.ts; the Amp adapter is index.ts.
// Install: link ~/.pi/agent/extensions/rex-doorbell.ts to this file (create_symlinks.sh does it).
// Only type imports from Pi, so the offline tests can load this file without a Pi host.
import type { ExtensionAPI, ExtensionContext } from '@earendil-works/pi-coding-agent'
import { resolve } from 'node:path'
import { createDoorbell, here, paneProperties, type Input } from './core.ts'

// Pi's own session ID rule (assertValidSessionId): `pi --session-id` accepts more than UUIDs.
const sessionPattern = /^[A-Za-z0-9](?:[A-Za-z0-9._-]*[A-Za-z0-9])?$/
const text = (value: string) => ({content: [{type: 'text' as const, text: value}], details: JSON.parse(value) as unknown})
type Held = {content: string, kind: string, panes: string[]}

export default function (pi: ExtensionAPI) {
  // One extension runtime serves one Pi session; /new, /resume, /fork and /reload replace it
  // after session_shutdown. The session ID is both owner and target, so a Pi registration
  // cannot be taken over or pointed at another session.
  let sessionID: string | undefined
  let context: ExtensionContext | undefined // Latest live context, for isIdle() and notices.
  let shutDown = false
  const early: string[] = [] // hostLog messages before a context is known.
  const held: Held[] = [] // Wakes waiting for Pi to become idle; never in Pi's clearable queue.
  // Sticky: an abort seen while busy (Escape during automatic compaction) makes the held
  // wakes record-only, even if the enclosing run later settles without an abort.
  let recordOnly = false
  const status = () => {
    try { if (context?.hasUI) context.ui.setStatus('rex-doorbell', held.length ? `doorbell: ${held.length} held` : undefined) } catch { /* stale */ }
  }
  const track = (ctx: ExtensionContext) => {
    sessionID = ctx.sessionManager.getSessionId(); context = ctx
    for (const message of early.splice(0)) hostLog(message)
  }
  const hostLog = (message: string) => {
    if (!context) { early.push(message); return }
    try {
      // Console output would corrupt the TUI; without a UI (print, json mode) stderr is safe.
      if (context.hasUI) context.ui.notify(message, 'warning')
      else process.stderr.write(`${message}\n`)
    } catch { /* stale after shutdown */ }
  }
  // One message per send, so one flush never starts more than one turn: a second turn-starting
  // message would land in Pi's steering queue (cleared by Escape) or a deferred settled action.
  const send = (items: Held[], triggerTurn: boolean) => {
    const panes = items.flatMap(item => item.panes)
    try {
      pi.sendMessage({customType: 'rex-doorbell', content: items.map(item => item.content).join('\n\n'), display: true,
        details: {kind: items[0].kind, panes}}, {triggerTurn})
    } catch (error) { doorbell.log('pi-send-failed', {target: sessionID, panes, triggerTurn, error: String(error)}); throw error }
    doorbell.log('pi-sent', {target: sessionID, panes, triggerTurn})
  }
  // Send the held wakes, plus any new one, as one message; at most one turn, none if record-only.
  const drain = (extra: Held[], triggerTurn: boolean) => {
    const items = [...held.splice(0), ...extra]
    const turn = triggerTurn && !recordOnly
    recordOnly = false; status()
    send(items, turn)
  }
  // Called from lifecycle events only, never on a timer. A custom message with triggerTurn
  // starts a run whenever Pi is not streaming, even during /compact or /tree, so send only
  // when Pi is fully idle; after an aborted run or compaction, record without a new turn.
  const flush = (ctx: ExtensionContext, aborted = false) => {
    try {
      track(ctx)
      if (aborted && held.length) recordOnly = true
      if (shutDown || held.length === 0 || !ctx.isIdle()) return
      drain([], true)
    } catch { /* logged by send, or a stale context after shutdown */ }
  }
  // Pi emits session_compact before it clears its compaction state, and queued prompts start
  // from compaction_end, so check on the next tick. Best effort: a later extension whose
  // session_compact handler awaits I/O can still make this check early (README, Known gaps).
  const flushSoon = (ctx: ExtensionContext) => { setImmediate(() => flush(ctx)) }
  const doorbell = createDoorbell({
    logFile: resolve(here, '../../../.amp/in/rex-doorbell-pi.jsonl'),
    hostLog: message => hostLog(message),
    deliver: async (target, content, kind, data) => {
      if (target !== sessionID) throw new Error(`Pi delivers only to its own session ${sessionID}, not ${target}`)
      const panes = typeof data.block === 'string' ? [`${data.session}/${data.block}`]
        : Array.isArray(data.panes) ? [...new Set(data.panes.map(String))] : []
      if (kind === 'dispose-append') { send([{content, kind, panes}], false); return } // Runtime is shutting down.
      // When idle, send now, with any wake still held: a throw reaches core.ts, which logs delivery
      // unknown. When busy, receipt means the adapter holds the wake; Pi gets it when idle, or as
      // a record at shutdown.
      if (context && !shutDown && context.isIdle()) { drain([{content, kind, panes}], true); return }
      held.push({content, kind, panes}); doorbell.log('pi-held', {target, panes, kind})
      // Visible at once, and in the footer until sent: Pi has no event after a cancelled or
      // failed /tree or a run that fails to start.
      if (context?.hasUI) try { context.ui.notify(`Rex doorbell: attention for ${panes.join(', ')} is held until this session is idle.`, 'info') } catch { /* stale */ }
      status()
    },
    validTarget: target => target === sessionID && sessionPattern.test(target),
  })
  pi.on('session_start', (_event, ctx) => track(ctx))
  pi.on('session_shutdown', async (_event, ctx) => {
    track(ctx); shutDown = true
    // Record held wakes in the outgoing session without starting a turn, then stop listeners.
    if (held.length) try { drain([], false) } catch { /* logged by send */ }
    await doorbell.dispose()
  })
  pi.on('agent_settled', (event, ctx) => flush(ctx, event.aborted))
  // Automatic compaction runs inside a run, whose agent_settled follows; only manual needs a check.
  pi.on('session_compact', (event, ctx) => { if (event.reason === 'manual') flushSoon(ctx) })
  // Aborted: record at once (also before a shutdown that aborted it). Failed: yield to queued prompts.
  pi.on('session_compact_failed', (event, ctx) => { if (event.aborted) flush(ctx, true); else flushSoon(ctx) })
  pi.on('session_tree', (_event, ctx) => flush(ctx)) // Pi clears the /tree state before this event.
  for (const event of ['agent_start', 'agent_settled'] as const) {
    pi.on(event, () => { if (sessionID && doorbell.watches(sessionID)) doorbell.log(event, {target: sessionID}) })
  }
  const caller = (ctx: ExtensionContext, signal: AbortSignal | undefined) => {
    track(ctx)
    return {id: ctx.sessionManager.getSessionId(), signal: signal ?? new AbortController().signal}
  }
  // Forward only the fields Pi's schema declares: a tool_call hook may add others after validation.
  const pane = (params: unknown) => {
    const p = params as Input
    return {session: p.session, block: p.block, ...(p.timeoutSeconds === undefined ? {} : {timeoutSeconds: p.timeoutSeconds})}
  }
  pi.registerTool({
    name: 'rex_doorbell_list',
    label: 'Rex doorbell list',
    description: 'List the live Rex registrations of this Pi session, with owner, target and deadline. Terminal outcomes are evicted and logged. This is not a worker-completion check.',
    parameters: {type: 'object', properties: {}, additionalProperties: false} as never,
    async execute() { return text(doorbell.list()) },
  })
  pi.registerTool({
    name: 'rex_doorbell_cancel',
    label: 'Rex doorbell cancel',
    description: 'Cancel one registration of this Pi session, freeing the pane for explicit re-arm. Stops only the listener, never the worker. An attention message already sent cannot be retracted.',
    parameters: {type: 'object', properties: paneProperties, required: ['session', 'block'], additionalProperties: false} as never,
    async execute(_toolCallId, params, signal, _onUpdate, ctx) {
      const {session, block} = pane(params)
      return text(await doorbell.cancel({session, block}, caller(ctx, signal)))
    },
  })
  pi.registerTool({
    name: 'rex_doorbell_arm',
    label: 'Rex doorbell arm',
    description: "Arm one Rex pane before sending it a task or follow-up, or after a notice if work remains. Wakes this Pi session with one attention message when the pane's root reports done/error/blocked, goes idle after working, exits, closes, loses coverage, or reaches the deadline (default 24 hours). Wait for state armed before sending; unarmed means no coverage; existing means the root already exited. Inspect a terminal baselineState before waiting. reused:true means the existing listener watches the next attention event, not a particular turn. No polling, retry, reconnect or turn inference; the message grants no approvals.",
    promptSnippet: 'Arm a one-shot Rex pane doorbell that wakes this session when the pane needs attention',
    parameters: {type: 'object', properties: {...paneProperties,
      timeoutSeconds: {type: 'integer', minimum: 1, maximum: 604800},
    }, required: ['session', 'block'], additionalProperties: false} as never,
    async execute(_toolCallId, params, signal, _onUpdate, ctx) { return text(await doorbell.arm(pane(params), caller(ctx, signal))) },
  })
}
