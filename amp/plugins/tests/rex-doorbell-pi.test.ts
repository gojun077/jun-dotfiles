import { afterEach, expect, mock, test } from 'bun:test'
import { EventEmitter } from 'node:events'
import { PassThrough } from 'node:stream'
import { copyFileSync, mkdirSync, mkdtempSync, readFileSync, realpathSync, rmSync, symlinkSync } from 'node:fs'
import { tmpdir } from 'node:os'
import { resolve } from 'node:path'

// Pi adapter, offline: a fake ExtensionAPI, no Pi host, Rex process or model call.
class FakeChild extends EventEmitter {
  pid = 42
  exitCode: number | null = null
  signalCode: string | null = null
  stdout = new PassThrough()
  stderr = new PassThrough()
  kill() { queueMicrotask(() => { this.signalCode = 'SIGTERM'; this.emit('exit'); this.stdout.end(); this.emit('close') }); return true }
}
let children: FakeChild[] = []
let commands: string[][] = []
mock.module('node:child_process', () => ({spawn: (command: string, args: string[]) => {
  commands.push([command, ...args])
  const child = new FakeChild(); children.push(child); return child
}}))
const cleanups: (() => Promise<void>)[] = []
afterEach(async () => { for (const cleanup of cleanups.splice(0)) await cleanup(); children = []; commands = [] })
const uuid = (n: number) => `00000000-0000-0000-0000-${String(n).padStart(12, '0')}`
const pane = (n = 1) => ({session: 'session:' + uuid(1), block: 'block:' + uuid(n)})
const frame = (n: number, kind: string, reason: string, extra = {}) => JSON.stringify({...pane(n), kind, reason, ...extra}) + '\n'
const flush = () => new Promise(resolve => setImmediate(resolve))

// Load pi.ts through a symlink from another directory, as ~/.pi/agent/extensions/ does.
async function setup(sessionID = uuid(7)) {
  const root = realpathSync(mkdtempSync(resolve(tmpdir(), 'doorbell-pi-')))
  const dir = resolve(root, 'amp/plugins/rex-doorbell')
  mkdirSync(dir, {recursive: true}); mkdirSync(resolve(root, 'extensions'))
  for (const file of ['pi.ts', 'core.ts']) copyFileSync(resolve(import.meta.dir, '../rex-doorbell', file), resolve(dir, file))
  const link = resolve(root, 'extensions/rex-doorbell.ts')
  symlinkSync(resolve(dir, 'pi.ts'), link)
  const tools: Record<string, any> = {}
  const handlers: Record<string, ((event: unknown, ctx: unknown) => unknown)[]> = {}
  const sent: {message: any, options: any}[] = []
  const notices: string[] = []
  const statuses: (string | undefined)[] = []
  const state = {failSend: false, idle: true}
  const api = {
    on(event: string, handler: (event: unknown, ctx: unknown) => unknown) { (handlers[event] ??= []).push(handler) },
    registerTool(tool: any) { tools[tool.name] = tool },
    sendMessage(message: unknown, options: unknown) {
      sent.push({message, options})
      if (state.failSend) throw new Error('This extension ctx is stale')
    },
  }
  const ctx = {hasUI: true, ui: {notify(message: string) { notices.push(message) }, setStatus(_key: string, value?: string) { statuses.push(value) }}, sessionManager: {getSessionId: () => sessionID}, isIdle: () => state.idle}
  const emit = async (event: string, payload = {}) => { for (const h of handlers[event] ?? []) await h({type: event, ...payload}, ctx) }
  ;(await import(link)).default(api)
  await emit('session_start', {reason: 'startup'})
  let shut = false
  const shutdown = async (reason = 'quit') => { if (!shut) { shut = true; await emit('session_shutdown', {reason}) } }
  cleanups.push(async () => { await shutdown(); rmSync(root, {recursive: true, force: true}) })
  const run = async (name: string, params: object, signal?: AbortSignal) => {
    const result = await tools[name].execute('call-1', params, signal, undefined, ctx)
    expect(result.content[0].type).toBe('text')
    expect(result.details).toEqual(JSON.parse(result.content[0].text))
    return result.details
  }
  return {root, dir, tools, sent, notices, statuses, shutdown, emit, state,
    arm: (n = 1, options = {}, signal?: AbortSignal) => run('rex_doorbell_arm', {...pane(n), ...options}, signal),
    list: () => run('rex_doorbell_list', {}),
    cancel: (n = 1) => run('rex_doorbell_cancel', pane(n)),
    log: () => readFileSync(resolve(root, '.amp/in/rex-doorbell-pi.jsonl'), 'utf8'),
  }
}

test('registers three tools; Pi schemas take no target override or takeover', async () => {
  const h = await setup()
  expect(Object.keys(h.tools).sort()).toEqual(['rex_doorbell_arm', 'rex_doorbell_cancel', 'rex_doorbell_list'])
  const arm = h.tools.rex_doorbell_arm.parameters
  expect(Object.keys(arm.properties).sort()).toEqual(['block', 'session', 'timeoutSeconds'])
  expect(arm.additionalProperties).toBe(false)
  expect(Object.keys(h.tools.rex_doorbell_cancel.parameters.properties).sort()).toEqual(['block', 'session'])
  expect(h.tools.rex_doorbell_arm.promptSnippet).toBeString()
})

test('symlinked load finds listen.lua and the log beside the real source', async () => {
  const h = await setup(); const pending = h.arm(1, {timeoutSeconds: 30})
  expect(commands[0].slice(0, 5)).toEqual(['rex', '--autostart=false', '--timeout', '2s', 'do'])
  expect(commands[0][5]).toBe(resolve(h.dir, 'listen.lua'))
  expect(commands[0].slice(6, 11)).toEqual(['-s', pane().session, '--for', '45s', '--fail-fast'])
  children[0].stdout.write(frame(1, 'armed', 'subscribed')); await pending
  expect(h.log()).toContain('"event":"armed"')
})

test('armed attention wakes this session once with a turn-triggering custom message', async () => {
  const h = await setup(); const pending = h.arm()
  children[0].stdout.write(frame(1, 'armed', 'subscribed', {baseline_state: 'working'}))
  expect(await h.arm()).toMatchObject({state: 'armed', reused: true})
  expect(await pending).toMatchObject({state: 'armed', reused: false, owner: uuid(7), target: uuid(7), baselineState: 'working'})
  children[0].stdout.write(frame(1, 'attention', 'child_exited', {exit_code: 3}))
  children[0].stdout.write(frame(1, 'attention', 'done')); await flush()
  expect(h.sent).toHaveLength(1)
  expect(h.sent[0].message).toMatchObject({customType: 'rex-doorbell', display: true, details: {kind: 'append'}})
  expect(h.sent[0].message.content).toContain('Rex doorbell: child_exited.')
  expect(h.sent[0].message.content).toContain('Root exit code: 3')
  expect(h.sent[0].options).toEqual({triggerTurn: true})
  expect(children[0].signalCode).toBe('SIGTERM')
  expect(await h.list()).toEqual([])
  expect(h.log()).toContain('append-receipt')
})

test('existing, unarmed and timeout outcomes', async () => {
  const h = await setup()
  let pending = h.arm(1); children[0].stdout.write(frame(1, 'existing', 'child_exited', {exit_code: 0}))
  expect(await pending).toMatchObject({state: 'existing', reason: 'child_exited'})
  pending = h.arm(2); children[1].stdout.write('not json\n')
  expect(await pending).toMatchObject({state: 'unarmed', reason: 'coverage_lost'})
  expect(h.sent).toHaveLength(0)
  pending = h.arm(3, {timeoutSeconds: 1}); children[2].stdout.write(frame(3, 'armed', 'subscribed')); await pending
  await Bun.sleep(1100)
  expect(h.sent).toHaveLength(1)
  expect(h.sent[0].message.content).toContain('Rex doorbell: timeout.')
  expect(await h.list()).toEqual([])
})

test('abort during startup cancels; cancel frees the pane without a message', async () => {
  const h = await setup(); const controller = new AbortController()
  const pending = h.arm(1, {}, controller.signal); controller.abort()
  expect(await pending).toMatchObject({state: 'cancelled'})
  const again = h.arm(1); children[1].stdout.write(frame(1, 'armed', 'subscribed')); await again
  expect(await h.cancel(1)).toMatchObject({state: 'cancelled'})
  expect(await h.cancel(1)).toEqual({state: 'absent'})
  expect(children.every(c => c.signalCode === 'SIGTERM')).toBe(true)
  expect(h.sent).toHaveLength(0)
})

test('session_shutdown stops listeners and records one warning without starting a turn', async () => {
  const h = await setup()
  const pending = [h.arm(1), h.arm(2)]
  children.forEach((c, i) => c.stdout.write(frame(i + 1, 'armed', 'subscribed'))); await Promise.all(pending)
  await h.shutdown('reload')
  expect(children.every(c => c.signalCode === 'SIGTERM' && c.stdout.destroyed)).toBe(true)
  expect(h.sent).toHaveLength(1)
  expect(h.sent[0].options).toEqual({triggerTurn: false})
  expect(h.sent[0].message.details).toEqual({kind: 'dispose-append', panes: [`${pane(1).session}/${pane(1).block}`, `${pane(2).session}/${pane(2).block}`]})
  expect(h.sent[0].message.content).toContain(pane(1).block)
  expect(h.sent[0].message.content).toContain(pane(2).block)
  expect(await h.list()).toEqual([])
  await expect(h.arm(3)).rejects.toThrow('disposed')
  expect(children).toHaveLength(2)
})

test('a throwing sendMessage (stale runtime) is logged as delivery unknown, not retried', async () => {
  const h = await setup(); const pending = h.arm()
  children[0].stdout.write(frame(1, 'armed', 'subscribed')); await pending
  h.state.failSend = true
  children[0].stdout.write(frame(1, 'attention', 'error')); await flush()
  expect(h.sent).toHaveLength(1)
  expect(h.log()).toContain('append-delivery-unknown')
  expect(await h.list()).toEqual([])
  await h.shutdown()
  expect(h.sent).toHaveLength(1) // nothing live remained, so no unload warning
})

test('a wake while Pi is busy is held, then sent once at agent_settled; an aborted run gets a record, not a turn', async () => {
  for (const aborted of [false, true]) {
    const h = await setup(); const pending = h.arm()
    children.at(-1)!.stdout.write(frame(1, 'armed', 'subscribed')); await pending
    h.state.idle = false // streaming: Pi's follow-up queue would be cleared by Escape, so hold instead
    children.at(-1)!.stdout.write(frame(1, 'attention', 'done')); await flush()
    expect(h.sent).toHaveLength(0)
    expect(h.log()).toContain('"event":"pi-held"')
    h.state.idle = true
    await h.emit('agent_settled', {aborted})
    await h.emit('agent_settled', {aborted: false})
    expect(h.sent).toHaveLength(1)
    expect(h.sent[0].message.content).toContain('Rex doorbell: done.')
    expect(h.sent[0].options).toEqual({triggerTurn: !aborted})
    await h.shutdown(); children = []
  }
})

test('a wake during manual /compact is sent on the tick after session_compact; one still held at shutdown is recorded', async () => {
  const h = await setup(); const one = h.arm(1); const two = h.arm(2)
  children.forEach((c, i) => c.stdout.write(frame(i + 1, 'armed', 'subscribed'))); await Promise.all([one, two])
  h.state.idle = false // manual /compact: not streaming, but not idle either
  children[0].stdout.write(frame(1, 'attention', 'done')); await flush()
  expect(h.notices.some(n => n.includes('held until this session is idle'))).toBe(true)
  await h.emit('session_compact', {reason: 'manual'}) // Pi emits this before clearing its compaction state
  expect(h.sent).toHaveLength(0)
  h.state.idle = true // ... then clears it synchronously, before the next tick
  await flush()
  expect(h.sent.map(s => s.options)).toEqual([{triggerTurn: true}])
  h.state.idle = false
  children[1].stdout.write(frame(2, 'attention', 'error')); await flush()
  await h.shutdown('quit')
  expect(h.sent).toHaveLength(2)
  expect(h.sent[1].message.content).toContain('Rex doorbell: error.')
  expect(h.sent[1].options).toEqual({triggerTurn: false})
})

test('several held wakes go out as one message that starts at most one turn', async () => {
  const h = await setup(); const pending = [h.arm(1), h.arm(2), h.arm(3)]
  children.forEach((c, i) => c.stdout.write(frame(i + 1, 'armed', 'subscribed'))); await Promise.all(pending)
  h.state.idle = false
  children.forEach((c, i) => c.stdout.write(frame(i + 1, 'attention', 'done'))); await flush()
  h.state.idle = true; await h.emit('session_tree')
  expect(h.sent).toHaveLength(1)
  expect(h.sent[0].options).toEqual({triggerTurn: true})
  for (const n of [1, 2, 3]) expect(h.sent[0].message.content).toContain(pane(n).block)
  expect(h.sent[0].message.details.panes).toHaveLength(3)
  expect(h.log()).toContain(`"panes":["${pane(1).session}/${pane(1).block}"]`)
})

test('an aborted compaction records a held wake without starting a turn', async () => {
  for (const aborted of [true, false]) {
    const h = await setup(); const pending = h.arm()
    children.at(-1)!.stdout.write(frame(1, 'armed', 'subscribed')); await pending
    h.state.idle = false
    children.at(-1)!.stdout.write(frame(1, 'attention', 'done')); await flush()
    h.state.idle = true; await h.emit('session_compact_failed', {reason: 'manual', aborted}); await flush()
    expect(h.sent.map(s => s.options)).toEqual([{triggerTurn: !aborted}])
    await h.shutdown(); children = []
  }
})

test('custom Pi session IDs work; injected target or takeover fields are ignored', async () => {
  const h = await setup('seat-1.custom_id'); const pending = h.arm(1, {targetThreadID: 'T-' + uuid(9), takeover: true})
  children[0].stdout.write(frame(1, 'armed', 'subscribed'))
  expect(await pending).toMatchObject({state: 'armed', owner: 'seat-1.custom_id', target: 'seat-1.custom_id'})
  children[0].stdout.write(frame(1, 'attention', 'done')); await flush()
  expect(h.sent).toHaveLength(1)
})

test('a listener stdout error after readiness reports coverage loss instead of crashing', async () => {
  const h = await setup(); const pending = h.arm()
  children[0].stdout.write(frame(1, 'armed', 'subscribed')); await pending
  children[0].stdout.emit('error', new Error('EIO'))
  children[0].stderr.emit('error', new Error('EIO'))
  await flush()
  expect(h.sent).toHaveLength(1)
  expect(h.sent[0].message.content).toContain('coverage_lost')
})

test('Escape during automatic compaction keeps held wakes record-only through a later normal settle', async () => {
  const h = await setup(); const pending = h.arm()
  children[0].stdout.write(frame(1, 'armed', 'subscribed')); await pending
  h.state.idle = false
  children[0].stdout.write(frame(1, 'attention', 'done')); await flush()
  await h.emit('session_compact_failed', {reason: 'threshold', aborted: true}) // still busy: nothing sent
  await h.emit('session_compact', {reason: 'threshold'}); await flush()     // automatic: no extra check
  expect(h.sent).toHaveLength(0)
  h.state.idle = true; await h.emit('agent_settled', {aborted: false})
  expect(h.sent.map(s => s.options)).toEqual([{triggerTurn: false}])
})

test('an idle wake also drains a wake still held; the footer shows held wakes until sent', async () => {
  const h = await setup(); const one = h.arm(1); const two = h.arm(2)
  children.forEach((c, i) => c.stdout.write(frame(i + 1, 'armed', 'subscribed'))); await Promise.all([one, two])
  h.state.idle = false // e.g. a /tree navigation that is then cancelled: Pi emits no event
  children[0].stdout.write(frame(1, 'attention', 'done')); await flush()
  expect(h.statuses.at(-1)).toBe('doorbell: 1 held')
  h.state.idle = true
  children[1].stdout.write(frame(2, 'attention', 'error')); await flush()
  expect(h.sent).toHaveLength(1)
  expect(h.sent[0].options).toEqual({triggerTurn: true})
  expect(h.sent[0].message.details.panes).toEqual([`${pane(1).session}/${pane(1).block}`, `${pane(2).session}/${pane(2).block}`])
  expect(h.statuses.at(-1)).toBeUndefined()
})
