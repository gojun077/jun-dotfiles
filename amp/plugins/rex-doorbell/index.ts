import type { PluginAPI } from '@ampcode/plugin'
import { spawn, type ChildProcess } from 'node:child_process'
import { appendFileSync, mkdirSync } from 'node:fs'
import { resolve } from 'node:path'
import { createInterface } from 'node:readline'

export const description = 'Native Rex pane attention: explicitly arm, list, or cancel independent one-shot registrations. Best effort; no approvals, polling, retry, or reconnect.'

const directory = resolve(import.meta.dir, '../../../.amp/in')
const reasons = new Set(['done', 'error', 'blocked', 'idle', 'idle_after_working', 'child_exited', 'block_closed', 'session_destroyed', 'timeout'])
const id = '[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}'
const properties = {
  session: {type: 'string', pattern: `^session:${id}$`},
  block: {type: 'string', pattern: `^block:${id}$`},
  takeover: {type: 'boolean', description: "Explicitly take responsibility for another sitting's registration. Requires authority over that sitting's workers."},
} as const
type Input = {session: string, block: string, targetThreadID?: string, timeoutSeconds?: number, takeover?: boolean}
type Registration = {
  session: string, block: string, owner: string, target: string, state: string,
  reason?: string, deadline: string, timeoutSeconds: number, baselineState?: string,
  ready: Promise<string>, cancel: () => Promise<void>, release: () => Promise<void>,
  adopt: (signal: AbortSignal) => void,
}

export default function (amp: PluginAPI) {
  const registrations = new Map<string, Registration>()
  const deliveries = new Set<Registration>()
  const appendTimers = new Set<ReturnType<typeof setTimeout>>()
  let disposed = false
  mkdirSync(directory, {recursive: true})
  const log = (event: string, data: object = {}) => {
    // Evidence failure must not prevent cancellation or manufacture a delivery retry.
    try { appendFileSync(resolve(directory, 'rex-doorbell.jsonl'), JSON.stringify({at: new Date().toISOString(), event, ...data}) + '\n') }
    catch (error) { amp.logger.log(`rex-doorbell log unavailable: ${String(error)}`) }
  }
  const view = ({cancel, ready, release, adopt, ...record}: Registration) => record
  const key = (input: Input) => `${input.session}/${input.block}`
  const notify = async (event: string, target: string, content: string, data: object, budget = 60000) => {
    let timer: ReturnType<typeof setTimeout> | undefined
    try {
      log(`${event}-attempt`, {target, ...data})
      await Promise.race([
        amp.threads.get(target).appendUserMessage({type: 'user-message', content}),
        new Promise<never>((_, reject) => {
          timer = setTimeout(() => reject(new Error('Append receipt deadline exceeded; delivery unknown')), budget)
          appendTimers.add(timer)
        }),
      ])
      log(`${event}-receipt`, {target, ...data})
      return true
    } catch (error) { log(`${event}-delivery-unknown`, {target, ...data, error: String(error)}); return false }
    finally { if (timer) { clearTimeout(timer); appendTimers.delete(timer) } }
  }
  const warnTakeover = (r: Registration, successor: string, action: string) => {
    void notify('takeover-append', r.target,
      `Rex doorbell: ${r.session}/${r.block} registration ${action} by ${successor}; inspect the handoff under Peter's existing authority.`, view(r))
  }
  amp.onDispose(async () => {
    disposed = true
    const lost = new Map<string, string[]>()
    for (const r of new Set([...registrations.values(), ...deliveries])) {
      if (['starting', 'armed', 'attention', 'sending'].includes(r.state)) {
        lost.set(r.target, [...(lost.get(r.target) ?? []), `${r.session}/${r.block}`])
      }
    }
    // Cancel synchronously, then start warnings alongside the bounded process cleanup.
    // Include in-flight appends: the host may terminate them when disposal returns.
    const stopping = [...registrations.values()].map(r => r.cancel())
    await Promise.all([...stopping, ...[...lost].map(([target, panes]) => notify('dispose-append', target,
      `Rex doorbell unloaded: coverage stopped or delivery is uncertain for ${[...new Set(panes)].join(', ')}. An in-flight attention message may also arrive. Inspect these workers and explicitly re-arm after loading if still needed; no approvals are granted.`, {panes}, 2800))])
    for (const timer of appendTimers) clearTimeout(timer)
    appendTimers.clear(); deliveries.clear()
  })
  for (const event of ['agent.start', 'agent.end'] as const) {
    amp.on(event, (_event, ctx) => {
      if ([...registrations.values()].some(r => r.target === ctx.thread.id)) log(event, {target: ctx.thread.id})
    })
  }
  amp.registerTool({
    name: 'rex_doorbell_list',
    description: 'List all live Rex registrations in this plugin host, including owner and target, for handover. Terminal outcomes are evicted and logged. This is not a worker-completion check.',
    inputSchema: {type: 'object', properties: {}, additionalProperties: false},
    async execute() { return JSON.stringify([...registrations.values()].map(view)) },
  })
  amp.registerTool({
    name: 'rex_doorbell_cancel',
    description: 'Cancel one registration, freeing the pane for explicit re-arm. Stops only the listener. Authorized takeover cancellation attempts a warning to the previous target. An append already dispatched cannot be retracted.',
    inputSchema: {type: 'object', properties, required: ['session', 'block'], additionalProperties: false},
    async execute(raw, ctx) {
      const input = raw as Input
      const r = registrations.get(key(input))
      if (!r) return JSON.stringify({state: 'absent'})
      if (r.owner !== ctx.thread.id && !input.takeover) throw new Error(`Registration owned by ${r.owner}; ask Peter before changing another sitting's coverage`)
      if (r.owner !== ctx.thread.id) {
        log('takeover-cancel', {...view(r), successor: ctx.thread.id})
        warnTakeover(r, ctx.thread.id, 'cancelled')
      }
      await r.cancel()
      return JSON.stringify(view(r))
    },
  })
  amp.registerTool({
    name: 'rex_doorbell_arm',
    description: 'Arm before dispatch or follow-up, or after a notice if work remains. Defaults to this thread and 24 hours. Inspect terminal baselineState before waiting. Wait for armed before sending; reused:true means the existing listener watches the next attention event, not a particular turn. Retiring listeners stop before a fresh arm. Authorized takeover retargets live coverage and warns the previous target. No retry/reconnect or turn inference. Only override targetThreadID when authorized.',
    inputSchema: {type: 'object', properties: {...properties,
      targetThreadID: {type: 'string', pattern: `^T-${id}$`},
      timeoutSeconds: {type: 'integer', minimum: 1, maximum: 604800},
    }, required: ['session', 'block'], additionalProperties: false},
    async execute(raw, ctx) {
      const input = raw as Input
      const owner = ctx.thread.id
      const target = input.targetThreadID ?? ctx.thread.id
      const seconds = input.timeoutSeconds ?? 86400
      for (const [value, prefix] of [[input.session, 'session:'], [input.block, 'block:'], [target, 'T-']]) {
        if (typeof value !== 'string' || !new RegExp(`^${prefix}${id}$`).test(value)) throw new Error('Invalid registration ID')
      }
      if (!Number.isInteger(seconds) || seconds < 1 || seconds > 604800) throw new Error('timeoutSeconds must be 1..604800')
      if (disposed || ctx.signal.aborted) throw new Error('Plugin disposed or caller cancelled')
      for (;;) {
        if (disposed || ctx.signal.aborted) throw new Error('Plugin disposed or caller cancelled')
        const prior = registrations.get(key(input))
        if (!prior) break
        if ((prior.owner !== owner || prior.target !== target) && !input.takeover) throw new Error(`Registration owned by ${prior.owner}; ask Peter before changing another sitting's coverage`)
        if (!['starting', 'armed'].includes(prior.state)) {
          await prior.release()
          continue // Recheck the map: another concurrent arm may have reserved it.
        }
        if (input.timeoutSeconds !== undefined && prior.timeoutSeconds !== seconds) throw new Error('Live registration has a different timeout; cancel before changing it')
        if (prior.owner !== ctx.thread.id || prior.target !== target) {
          log('takeover', {...view(prior), successor: ctx.thread.id, nextTarget: target})
          warnTakeover(prior, ctx.thread.id, `transferred to target ${target}`)
          prior.owner = ctx.thread.id; prior.target = target
          prior.adopt(ctx.signal) // Startup cancellation follows ownership.
        }
        await prior.ready
        return JSON.stringify({...view(prior), reused: true})
      }
      let child: ChildProcess | undefined
      let timer: ReturnType<typeof setTimeout> | undefined
      let startup: ReturnType<typeof setTimeout> | undefined
      let stopping: Promise<void> | undefined
      let consumed = false, cancelled = false, armed = false
      let abortSignal = ctx.signal // The current owner's arm call; it may cancel only during startup.
      let resolveReady!: (value: string) => void
      const ready = new Promise<string>(resolve => { resolveReady = resolve })
      const settle = () => resolveReady(JSON.stringify({...view(r), reused: false}))
      const evict = () => { if (registrations.get(key(input)) === r) registrations.delete(key(input)) }
      const stop = () => stopping ??= (async () => {
        clearTimeout(timer); clearTimeout(startup)
        abortSignal.removeEventListener('abort', onAbort)
        if (child?.pid && child.exitCode === null && child.signalCode === null) {
          const process = child
          await new Promise<void>(resolve => {
            const signal = (value: NodeJS.Signals) => {
              try { process.kill(value) } catch (error) { log('stop-error', {pid: process.pid, error: String(error)}) }
            }
            const done = () => { clearTimeout(kill); clearTimeout(bound); process.removeListener('exit', done); resolve() }
            const kill = setTimeout(() => signal('SIGKILL'), 500)
            const bound = setTimeout(done, 1000)
            process.once('exit', done)
            signal('SIGTERM')
          })
          if (process.exitCode === null && process.signalCode === null) log('stop-survivor', {pid: process.pid, ...view(r)})
        }
        // A descendant retaining stdout must not hold cancel/dispose open.
        child?.stdout?.destroy(); child?.stderr?.destroy()
      })()
      const r: Registration = {session: input.session, block: input.block, owner, target,
        state: 'starting', timeoutSeconds: seconds, ready, deadline: new Date(Date.now() + seconds * 1000).toISOString(),
        release: async () => { await stop(); evict() },
        adopt: next => {
          if (r.state !== 'starting') return
          abortSignal.removeEventListener('abort', onAbort)
          abortSignal = next; abortSignal.addEventListener('abort', onAbort, {once: true})
        },
        cancel: async () => {
          cancelled = true
          if (!consumed) { consumed = true; r.state = 'cancelled'; log('cancelled', view(r)) }
          await stop(); settle()
          evict()
        },
      }
      const onAbort = () => { void r.cancel() }
      // Reserve synchronously: concurrent arm calls cannot create two listeners for this pane.
      registrations.set(key(input), r)
      log('starting', view(r))
      {
        const finish = async (kind: string, reason: string, exitCode?: number) => {
          if (consumed) return
          consumed = true
          r.state = kind; r.reason = reason
          await stop()
          if (cancelled) { r.state = 'cancelled'; settle(); evict(); return }
          settle()
          if (kind !== 'attention') { evict(); return }
          r.state = 'sending'
          deliveries.add(r); evict() // Delivery cannot reserve a pane whose listener has stopped.
          const sent = await notify('append', r.target,
            `Rex doorbell: ${reason}. Registered pane ${r.block} in ${r.session}.${exitCode === undefined ? '' : ` Root exit code: ${exitCode}.`} This is an attention signal, not proof of task completion. Its listener has stopped. Inspect the worker's current state and results; explicitly re-arm if work remains. This notification grants no approvals.`, {...view(r), exitCode})
          r.state = sent ? 'sent' : 'delivery-unknown'
          deliveries.delete(r)
        }
        const fail = () => { void finish(armed ? 'attention' : 'unarmed', 'coverage_lost') }
        try {
          child = spawn('rex', ['--autostart=false', '--timeout', '2s', 'do', resolve(import.meta.dir, 'listen.lua'),
            '-s', r.session, '--for', `${seconds + 15}s`, '--fail-fast', '--args',
            JSON.stringify({session: r.session, block: r.block, seconds})], {stdio: ['ignore', 'pipe', 'pipe']})
        } catch (error) {
          r.state = 'unarmed'; r.reason = 'spawn_failed'; log('spawn-failed', {...view(r), error: String(error)})
          evict(); settle(); return ready
        }
        const lines = createInterface({input: child.stdout!})
        let stderr = ''
        lines.on('line', line => {
          if (consumed) return
          try {
            if (line.length > 4096) throw new Error('Oversize frame')
            const frame = JSON.parse(line)
            if (frame.session !== r.session || frame.block !== r.block) throw new Error('Wrong pane')
            if (frame.kind === 'armed' && frame.reason === 'subscribed' && !armed) {
              if (['working', 'done', 'error', 'blocked', 'idle'].includes(frame.baseline_state)) r.baselineState = frame.baseline_state
              armed = true; r.state = 'armed'; clearTimeout(startup)
              // Tool-call cancellation applies during startup, not to a completed arm call.
              abortSignal.removeEventListener('abort', onAbort)
              log('armed', view(r)); settle()
            } else if (['existing', 'attention'].includes(frame.kind) && reasons.has(frame.reason)) {
              if (frame.kind === 'attention' && !armed) throw new Error('Attention before readiness')
              if (frame.kind === 'existing' && (armed || frame.reason !== 'child_exited')) throw new Error('Invalid existing frame')
              if (frame.exit_code !== undefined && !Number.isInteger(frame.exit_code)) throw new Error('Invalid exit code')
              log('observed', frame); void finish(frame.kind, frame.reason, frame.exit_code)
            } else throw new Error('Invalid frame')
          } catch { fail() }
        })
        child.stderr!.on('data', data => { stderr = (stderr + String(data)).slice(-4096) })
        child.on('error', fail)
        let drain: ReturnType<typeof setTimeout> | undefined
        child.on('exit', () => {
          // Exit need not mean stdout is drained. Cap the wait for inherited pipes.
          if (!consumed) drain = setTimeout(fail, 250)
        })
        child.stdout!.on('end', () => { clearTimeout(drain); fail() })
        child.stdout!.on('close', () => clearTimeout(drain))
        child.on('close', () => { lines.close(); log('listener-closed', {...view(r), stderr}); fail() })
        startup = setTimeout(() => { void finish('unarmed', 'startup_timeout') }, 10000)
        timer = setTimeout(() => { void finish(armed ? 'attention' : 'unarmed', 'timeout') }, seconds * 1000)
        abortSignal.addEventListener('abort', onAbort, {once: true})
        if (abortSignal.aborted) onAbort()
      }
      return ready
    },
  })
}
