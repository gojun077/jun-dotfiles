// Host-neutral rex-doorbell core, shared by the Amp plugin (index.ts) and the Pi extension (pi.ts).
// The host adapter supplies identity, delivery and logging; this module owns registrations,
// the Rex listener process and the one-shot attention contract described in README.md.
import { spawn, type ChildProcess } from 'node:child_process'
import { appendFileSync, mkdirSync } from 'node:fs'
import { dirname, resolve } from 'node:path'
import { createInterface } from 'node:readline'
import { fileURLToPath } from 'node:url'

// Bun and jiti both resolve a symlinked entry point to its real path, so listen.lua stays beside this file.
export const here = dirname(fileURLToPath(import.meta.url))
export const id = '[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}'
export const paneProperties = {
  session: {type: 'string', pattern: `^session:${id}$`},
  block: {type: 'string', pattern: `^block:${id}$`},
} as const
const reasons = new Set(['done', 'error', 'blocked', 'idle', 'idle_after_working', 'child_exited', 'block_closed', 'session_destroyed', 'timeout'])

export type Input = {session: string, block: string, targetThreadID?: string, timeoutSeconds?: number, takeover?: boolean}
export type Caller = {id: string, signal: AbortSignal}
export type DeliveryKind = 'append' | 'takeover-append' | 'dispose-append'
export type Host = {
  logFile: string
  hostLog: (message: string) => void
  // Resolve once the host has accepted the message; reject when delivery failed.
  deliver: (target: string, content: string, kind: DeliveryKind, data: Record<string, unknown>) => Promise<void>
  validTarget: (target: string) => boolean
}
type Registration = {
  session: string, block: string, owner: string, target: string, state: string,
  reason?: string, deadline: string, timeoutSeconds: number, baselineState?: string,
  ready: Promise<string>, cancel: () => Promise<void>, release: () => Promise<void>,
  adopt: (signal: AbortSignal) => void,
}

export function createDoorbell(host: Host) {
  const registrations = new Map<string, Registration>()
  const deliveries = new Set<Registration>()
  const appendTimers = new Set<ReturnType<typeof setTimeout>>()
  let disposed = false
  try { mkdirSync(dirname(host.logFile), {recursive: true}) }
  catch (error) { host.hostLog(`rex-doorbell log directory unavailable: ${String(error)}`) }
  const log = (event: string, data: object = {}) => {
    // Evidence failure must not prevent cancellation or manufacture a delivery retry.
    try { appendFileSync(host.logFile, JSON.stringify({at: new Date().toISOString(), event, ...data}) + '\n') }
    catch (error) { host.hostLog(`rex-doorbell log unavailable: ${String(error)}`) }
  }
  const view = ({cancel, ready, release, adopt, ...record}: Registration) => record
  const key = (input: Input) => `${input.session}/${input.block}`
  const notify = async (event: DeliveryKind, target: string, content: string, data: Record<string, unknown>, budget = 60000) => {
    let timer: ReturnType<typeof setTimeout> | undefined
    try {
      log(`${event}-attempt`, {target, ...data})
      await Promise.race([
        host.deliver(target, content, event, data),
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
  const ownedError = (owner: string) => new Error(`Registration owned by ${owner}; ask Peter before changing another sitting's coverage`)

  const dispose = async () => {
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
  }

  const list = () => JSON.stringify([...registrations.values()].map(view))

  const cancel = async (input: Input, caller: Caller) => {
    const r = registrations.get(key(input))
    if (!r) return JSON.stringify({state: 'absent'})
    if (r.owner !== caller.id && !input.takeover) throw ownedError(r.owner)
    if (r.owner !== caller.id) {
      log('takeover-cancel', {...view(r), successor: caller.id})
      warnTakeover(r, caller.id, 'cancelled')
    }
    await r.cancel()
    return JSON.stringify(view(r))
  }

  const arm = async (input: Input, caller: Caller): Promise<string> => {
    const owner = caller.id
    const target = input.targetThreadID ?? caller.id
    const seconds = input.timeoutSeconds ?? 86400
    for (const [value, prefix] of [[input.session, 'session:'], [input.block, 'block:']]) {
      if (typeof value !== 'string' || !new RegExp(`^${prefix}${id}$`).test(value)) throw new Error('Invalid registration ID')
    }
    if (typeof target !== 'string' || !host.validTarget(target)) throw new Error('Invalid registration ID')
    if (!Number.isInteger(seconds) || seconds < 1 || seconds > 604800) throw new Error('timeoutSeconds must be 1..604800')
    if (disposed || caller.signal.aborted) throw new Error('Plugin disposed or caller cancelled')
    for (;;) {
      if (disposed || caller.signal.aborted) throw new Error('Plugin disposed or caller cancelled')
      const prior = registrations.get(key(input))
      if (!prior) break
      if ((prior.owner !== owner || prior.target !== target) && !input.takeover) throw ownedError(prior.owner)
      if (!['starting', 'armed'].includes(prior.state)) {
        await prior.release()
        continue // Recheck the map: another concurrent arm may have reserved it.
      }
      if (input.timeoutSeconds !== undefined && prior.timeoutSeconds !== seconds) throw new Error('Live registration has a different timeout; cancel before changing it')
      if (prior.owner !== caller.id || prior.target !== target) {
        log('takeover', {...view(prior), successor: caller.id, nextTarget: target})
        warnTakeover(prior, caller.id, `transferred to target ${target}`)
        prior.owner = caller.id; prior.target = target
        prior.adopt(caller.signal) // Startup cancellation follows ownership.
      }
      await prior.ready
      return JSON.stringify({...view(prior), reused: true})
    }
    let child: ChildProcess | undefined
    let timer: ReturnType<typeof setTimeout> | undefined
    let startup: ReturnType<typeof setTimeout> | undefined
    let stopping: Promise<void> | undefined
    let consumed = false, cancelled = false, armed = false
    let abortSignal = caller.signal // The current owner's arm call; it may cancel only during startup.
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
      child = spawn('rex', ['--autostart=false', '--timeout', '2s', 'do', resolve(here, 'listen.lua'),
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
    // An unhandled pipe or readline error would crash the host; treat it as lost coverage.
    lines.on('error', fail)
    child.stdout!.on('error', fail)
    child.stderr!.on('error', error => log('stderr-error', {...view(r), error: String(error)}))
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
    return ready
  }

  const watches = (target: string) => [...registrations.values()].some(r => r.target === target)
  return {arm, cancel, list, dispose, log, watches}
}
