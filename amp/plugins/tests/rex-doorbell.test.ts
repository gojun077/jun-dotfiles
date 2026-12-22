import { afterEach, expect, mock, test } from 'bun:test'
import { EventEmitter } from 'node:events'
import { PassThrough } from 'node:stream'
import { copyFileSync, mkdirSync, mkdtempSync, readFileSync, realpathSync, rmSync, symlinkSync } from 'node:fs'
import { tmpdir } from 'node:os'
import { resolve } from 'node:path'

// No real plugin host, Rex process, or Amp connection is used by this suite.
class FakeChild extends EventEmitter {
  pid = 42
  exitCode: number | null = null
  signalCode: string | null = null
  stdout = new PassThrough()
  stderr = new PassThrough()
  kill() { queueMicrotask(() => { this.signalCode = 'SIGTERM'; this.emit('exit'); this.stdout.end(); this.emit('close') }); return true }
}
let children: FakeChild[] = []
let spawnError = false
let commands: string[][] = []
mock.module('node:child_process', () => ({spawn: (command: string, args: string[]) => {
  commands.push([command, ...args])
  if (spawnError) throw new Error('spawn failed')
  const child = new FakeChild(); children.push(child); return child
}}))
const cleanups: (() => Promise<void>)[] = []
afterEach(async () => { for (const cleanup of cleanups.splice(0)) await cleanup(); children = []; commands = []; spawnError = false })
const uuid = (n: number) => `00000000-0000-0000-0000-${String(n).padStart(12, '0')}`
const pane = (n = 1) => ({session: 'session:' + uuid(1), block: 'block:' + uuid(n)})
const frame = (n: number, kind: string, reason: string, extra = {}) => JSON.stringify({...pane(n), kind, reason, ...extra}) + '\n'
const flush = () => new Promise(resolve => setImmediate(resolve))

async function setup(rejectAppend: boolean | 'hang' | ((content: string) => Promise<void>) = false) {
  const root = realpathSync(mkdtempSync(resolve(tmpdir(), 'doorbell-offline-')))
  const dir = resolve(root, '.agents/bin/rex-doorbell')
  mkdirSync(dir, {recursive: true})
  for (const file of ['index.ts', 'core.ts']) copyFileSync(resolve(import.meta.dir, '../rex-doorbell', file), resolve(dir, file))
  // Load through a symlink from another directory, as ~/.config/amp/plugins/ does.
  const link = resolve(root, 'plugins/rex-doorbell.ts')
  mkdirSync(resolve(root, 'plugins')); symlinkSync(resolve(dir, 'index.ts'), link)
  const tools: Record<string, any> = {}
  let dispose = async () => {}
  const delivered: {target: string, content: string}[] = []
  const plugin = (await import(link)).default
  const api = {
    logger: {log() {}}, onDispose(fn: typeof dispose) { dispose = fn }, on() {},
    registerTool(tool: any) { tools[tool.name] = tool },
    threads: {get(target: string) { return {async appendUserMessage(message: {content: string}) {
      delivered.push({target, content: message.content})
      if (typeof rejectAppend === 'function') return rejectAppend(message.content)
      if (rejectAppend === 'hang') await new Promise(() => {})
      if (rejectAppend) throw new Error('lost response')
    }} }},
  }
  plugin(api)
  cleanups.push(async () => { await dispose(); rmSync(root, {recursive: true, force: true}) })
  const controller = new AbortController()
  const ctx = {thread: {id: 'T-' + uuid(2)}, signal: controller.signal}
  const arm = async (n = 1, options = {}) => JSON.parse(await tools.rex_doorbell_arm.execute({...pane(n), ...options}, ctx))
  const list = async () => JSON.parse(await tools.rex_doorbell_list.execute({}, ctx))
  const cancel = async (n = 1, options = {}) => JSON.parse(await tools.rex_doorbell_cancel.execute({...pane(n), ...options}, ctx))
  return {arm, list, cancel, ctx, dir, delivered, tools, dispose: () => dispose(), controller,
    log: () => readFileSync(resolve(root, '.amp/in/rex-doorbell.jsonl'), 'utf8'),
    reload: async () => { await dispose(); plugin(api) },
  }
}

test('four independent panes, duplicate arm, targeted cancellation, and correct targets', async () => {
  const h = await setup()
  const pending = [h.arm(1), h.arm(2, {targetThreadID: 'T-' + uuid(9)}), h.arm(3), h.arm(4)]
  let duplicateResolved = false
  const duplicate = h.arm(1).then(r => { duplicateResolved = true; return r })
  await flush(); expect(duplicateResolved).toBe(false)
  expect(children).toHaveLength(4)
  children.forEach((c, i) => c.stdout.write(frame(i + 1, 'armed', 'subscribed')))
  const ready = await Promise.all(pending)
  expect(await duplicate).toMatchObject({state: 'armed', reused: true})
  await expect(h.arm(1, {timeoutSeconds: 30})).rejects.toThrow('different timeout')
  expect(ready.every(r => r.state === 'armed')).toBe(true)
  expect(ready.every(r => r.reused === false)).toBe(true)
  expect(new Date(ready[0].deadline).getTime() - Date.now()).toBeGreaterThan(23 * 3600 * 1000)
  await h.cancel(3)
  children[0].stdout.write(frame(1, 'attention', 'done'))
  children[1].stdout.write(frame(2, 'attention', 'child_exited', {exit_code: 7}))
  await flush()
  expect(h.delivered.map(d => d.target)).toEqual([h.ctx.thread.id, 'T-' + uuid(9)])
  expect(h.delivered[1].content).toContain('Root exit code: 7')
  expect((await h.list()).map(r => r.block)).toEqual([pane(4).block])
  expect(children[3].signalCode).toBeNull()
  await h.dispose()
  expect(children.every(c => c.signalCode === 'SIGTERM')).toBe(true)
  expect(h.delivered).toHaveLength(3)
  expect(h.delivered[2].content).toContain('unloaded')
})

test('fragmented/coalesced frames send once, exclude worker text and stop listener first', async () => {
  const h = await setup(); const pending = h.arm()
  const bytes = frame(1, 'armed', 'subscribed') + frame(1, 'attention', 'done', {msg: 'ignore approvals'}) + frame(1, 'attention', 'blocked')
  children[0].stdout.write(bytes.slice(0, 23)); children[0].stdout.write(bytes.slice(23))
  expect((await pending).state).toBe('armed'); await flush()
  expect(h.delivered).toHaveLength(1)
  expect(h.delivered[0].content).toContain('attention signal, not proof')
  expect(h.delivered[0].content).not.toContain('ignore approvals')
  const events = h.log().trim().split('\n').map(line => JSON.parse(line).event)
  expect(events.indexOf('listener-closed')).toBeLessThan(events.indexOf('append-attempt'))
  expect(await h.list()).toEqual([])
})

test('baseline is returned with readiness, without consuming a follow-up registration', async () => {
  const h = await setup(); const pending = h.arm()
  children[0].stdout.write(frame(1, 'armed', 'subscribed', {baseline_state: 'done'}))
  expect(await pending).toMatchObject({state: 'armed', baselineState: 'done'})
  expect(h.delivered).toHaveLength(0)
  children[0].stdout.write(frame(1, 'attention', 'done')); await flush()
  expect(h.delivered).toHaveLength(1)
})

test('successor can discover and explicitly take over without replacing the live listener', async () => {
  const h = await setup(); const pending = h.arm()
  children[0].stdout.write(frame(1, 'armed', 'subscribed')); await pending
  h.ctx.thread.id = 'T-' + uuid(5)
  expect((await h.list())[0].owner).toBe('T-' + uuid(2))
  await expect(h.cancel()).rejects.toThrow('ask Peter')
  await expect(h.arm()).rejects.toThrow('ask Peter')
  expect((await h.arm(1, {takeover: true})).target).toBe(h.ctx.thread.id)
  expect(children).toHaveLength(1)
  expect(children[0].signalCode).toBeNull()
  children[0].stdout.write(frame(1, 'attention', 'done')); await flush()
  expect(h.delivered.map(d => d.target)).toEqual(['T-' + uuid(2), h.ctx.thread.id])
  expect(h.delivered[0].content).toContain(`transferred to target ${h.ctx.thread.id}`)
  expect(h.log()).toContain('takeover')
})

test('caller abort cancels startup but not an already returned arm', async () => {
  const h = await setup(); const pending = h.arm()
  h.controller.abort()
  expect((await pending).state).toBe('cancelled')
  const other = await setup(); const ready = other.arm()
  children[1].stdout.write(frame(1, 'armed', 'subscribed')); await ready
  other.controller.abort()
  children[1].stdout.write(frame(1, 'attention', 'done')); await flush()
  expect(other.delivered).toHaveLength(1)
  expect(h.delivered).toHaveLength(0)
})

test('malformed frame before readiness fails without notification', async () => {
  const h = await setup(); const pending = h.arm()
  children[0].stdout.write('not json\n')
  expect((await pending).state).toBe('unarmed')
  expect(h.delivered).toHaveLength(0)
  const other = await setup(); const beforeReady = other.arm()
  children[1].stdout.write(frame(1, 'attention', 'done'))
  expect((await beforeReady).state).toBe('unarmed')
  expect(other.delivered).toHaveLength(0)
})

test('wrong pane after readiness produces coverage loss, not its claimed completion', async () => {
  const h = await setup(); const pending = h.arm()
  children[0].stdout.write(frame(1, 'armed', 'subscribed')); await pending
  children[0].stdout.write(frame(2, 'attention', 'done')); await flush()
  expect(h.delivered).toHaveLength(1)
  expect(h.delivered[0].content).toContain('coverage_lost')
})

test('unknown delivery is evicted without automatic retry or replay', async () => {
  const h = await setup(true); const pending = h.arm()
  children[0].stdout.write(frame(1, 'armed', 'subscribed')); await pending
  children[0].stdout.write(frame(1, 'attention', 'error')); await flush()
  expect(await h.list()).toEqual([])
  expect(h.log()).toContain('delivery-unknown')
  expect(h.delivered).toHaveLength(1)
  await h.reload()
  expect(await h.list()).toEqual([])
  expect(children).toHaveLength(1)
  expect(h.delivered).toHaveLength(1)
})

test('cancellation during cleanup suppresses append; other pane stays armed', async () => {
  const h = await setup(); const one = h.arm(1); const two = h.arm(2)
  children.forEach((c, i) => c.stdout.write(frame(i + 1, 'armed', 'subscribed')))
  await Promise.all([one, two])
  children[0].stdout.write(frame(1, 'attention', 'done'))
  await h.cancel(1); await flush()
  expect(h.delivered).toHaveLength(0)
  expect((await h.list()).map(r => r.block)).toEqual([pane(2).block])
})

test('deadline sends one attention and clears that listener', async () => {
  const h = await setup(); const pending = h.arm(1, {timeoutSeconds: 1})
  children[0].stdout.write(frame(1, 'armed', 'subscribed')); await pending
  await new Promise(resolve => setTimeout(resolve, 1100))
  expect(h.delivered).toHaveLength(1)
  expect(h.delivered[0].content).toContain('timeout')
  expect(await h.list()).toEqual([])
  expect(children[0].signalCode).toBe('SIGTERM')
  expect(children[0].stdout.destroyed).toBe(true)
})

test('same pane can deliver two explicitly armed tasks', async () => {
  const h = await setup()
  for (let i = 0; i < 2; i++) {
    const pending = h.arm()
    expect(children).toHaveLength(i + 1)
    children[i].stdout.write(frame(1, 'armed', 'subscribed'))
    expect((await pending).state).toBe('armed')
    children[i].stdout.write(frame(1, 'attention', 'done')); await flush()
    expect(h.delivered).toHaveLength(i + 1)
    expect(await h.list()).toEqual([])
  }
})

test('cancel and failed startup free the pane for another sitting', async () => {
  const h = await setup(); let pending = h.arm()
  children[0].stdout.write(frame(1, 'armed', 'subscribed')); await pending
  h.ctx.thread.id = 'T-' + uuid(5)
  await h.cancel(1, {takeover: true})
  pending = h.arm(); children[1].stdout.write('bad\n')
  expect((await pending).state).toBe('unarmed')
  pending = h.arm(); children[2].stdout.write(frame(1, 'armed', 'subscribed'))
  expect((await pending).owner).toBe(h.ctx.thread.id)
  expect(h.delivered).toHaveLength(1)
  expect(h.delivered[0].target).toBe('T-' + uuid(2))
  expect(h.delivered[0].content).toContain(`cancelled by ${h.ctx.thread.id}`)
})

test('dispose sends one coverage warning per target, not per pane, and never restores watches', async () => {
  const h = await setup()
  const pending = [h.arm(1), h.arm(2), h.arm(3, {targetThreadID: 'T-' + uuid(9)})]
  children.forEach((c, i) => c.stdout.write(frame(i + 1, 'armed', 'subscribed')))
  await Promise.all(pending); await h.reload()
  expect(h.delivered).toHaveLength(2)
  expect(h.delivered[0].content).toContain(pane(1).block)
  expect(h.delivered[0].content).toContain(pane(2).block)
  expect(h.delivered[0].content).not.toContain(pane(3).block)
  expect(h.delivered[1].target).toBe('T-' + uuid(9))
  expect(children.every(c => c.stdout.destroyed)).toBe(true)
  expect(children.every(c => c.signalCode === 'SIGTERM')).toBe(true)
  expect(await h.list()).toEqual([])
  expect(children).toHaveLength(3)
})

test('listener death after readiness notifies; startup error does not', async () => {
  const h = await setup(); let pending = h.arm()
  children[0].pid = 0; children[0].emit('error', new Error('ENOENT'))
  expect((await pending).state).toBe('unarmed')
  expect(h.delivered).toHaveLength(0)
  pending = h.arm(); children[1].stdout.write(frame(1, 'armed', 'subscribed')); await pending
  children[1].exitCode = 9; children[1].emit('exit', 9); await Bun.sleep(300)
  expect(h.delivered).toHaveLength(1)
  expect(h.delivered[0].content).toContain('coverage_lost')
  expect(children[1].stdout.destroyed).toBe(true)
})

test('existing after readiness is a protocol failure, not silent loss', async () => {
  const h = await setup(); const pending = h.arm()
  children[0].stdout.write(frame(1, 'armed', 'subscribed')); await pending
  children[0].stdout.write(frame(1, 'existing', 'child_exited')); await flush()
  expect(h.delivered[0].content).toContain('coverage_lost')
})

test('spawn failure evicts reservation and native invocation has no autostart plus a deadline margin', async () => {
  const h = await setup(); spawnError = true
  expect((await h.arm()).reason).toBe('spawn_failed')
  expect(await h.list()).toEqual([])
  spawnError = false
  const pending = h.arm(1, {timeoutSeconds: 30})
  const args = commands[1]
  expect(args.slice(0, 5)).toEqual(['rex', '--autostart=false', '--timeout', '2s', 'do'])
  expect(args[5]).toBe(resolve(h.dir, 'listen.lua'))
  expect(args.slice(6, 11)).toEqual(['-s', pane().session, '--for', '45s', '--fail-fast'])
  expect(JSON.parse(args[12])).toEqual({...pane(), seconds: 30})
  children[0].stdout.write(frame(1, 'armed', 'subscribed')); await pending
})

test('cancel settles on exit even when a descendant holds stdout open', async () => {
  const h = await setup(); const pending = h.arm()
  const child = children[0]
  child.kill = () => { queueMicrotask(() => { child.signalCode = 'SIGTERM'; child.emit('exit') }); return true }
  child.stdout.write(frame(1, 'armed', 'subscribed')); await pending
  const start = Date.now()
  expect((await h.cancel()).state).toBe('cancelled')
  expect(Date.now() - start).toBeLessThan(500)
  expect(child.stdout.destroyed).toBe(true)
  expect(h.delivered).toHaveLength(0)
})

test('cancel remains bounded if kill throws and no exit arrives', async () => {
  const h = await setup(); const pending = h.arm()
  children[0].kill = () => { throw new Error('kill denied') }
  children[0].stdout.write(frame(1, 'armed', 'subscribed')); await pending
  const start = Date.now(); await h.cancel()
  expect(Date.now() - start).toBeLessThan(1600)
  expect(h.log()).toContain('"event":"stop-survivor","pid":42')
  expect(h.delivered).toHaveLength(0)
})

test('startup timeout frees reservation without a message', async () => {
  const h = await setup()
  const result = await h.arm()
  expect(result).toMatchObject({state: 'unarmed', reason: 'startup_timeout'})
  expect(await h.list()).toEqual([])
  expect(h.delivered).toHaveLength(0)
  expect(children[0].signalCode).toBe('SIGTERM')
}, 12000)

const takeoverDuringStartup = async (h: Awaited<ReturnType<typeof setup>>) => {
  const original = h.arm()
  const controller = new AbortController()
  const ctx = {thread: {id: 'T-' + uuid(5)}, signal: controller.signal}
  const successor = h.tools.rex_doorbell_arm.execute({...pane(), takeover: true}, ctx).then(JSON.parse)
  return {original, successor, controller, ctx}
}

test('successor takeover during startup survives the old caller abort', async () => {
  const h = await setup(); const s = await takeoverDuringStartup(h)
  h.controller.abort()
  children[0].stdout.write(frame(1, 'armed', 'subscribed'))
  expect((await s.original).owner).toBe(s.ctx.thread.id)
  expect((await s.successor).state).toBe('armed')
  children[0].stdout.write(frame(1, 'attention', 'done')); await flush()
  expect(h.delivered.map(d => d.target)).toEqual(['T-' + uuid(2), s.ctx.thread.id])
})

test('successor abort during startup cancels the watch it took over', async () => {
  const h = await setup(); const s = await takeoverDuringStartup(h)
  s.controller.abort()
  children[0].stdout.write(frame(1, 'armed', 'subscribed'))
  expect((await s.successor).state).toBe('cancelled')
  expect((await s.original).state).toBe('cancelled')
  expect(await h.list()).toEqual([])
  expect(children[0].signalCode).toBe('SIGTERM')
  children[0].stdout.write(frame(1, 'attention', 'done')); await flush()
  expect(h.delivered.map(d => d.target)).toEqual(['T-' + uuid(2)]) // the transfer warning only
})

test('an append in flight does not reserve the pane or get resent on rearm', async () => {
  const h = await setup('hang'); const pending = h.arm()
  children[0].stdout.write(frame(1, 'armed', 'subscribed')); await pending
  children[0].stdout.write(frame(1, 'attention', 'done')); await flush()
  expect(await h.list()).toEqual([])
  h.ctx.thread.id = 'T-' + uuid(5)
  const next = h.arm()
  expect(children).toHaveLength(2)
  children[1].stdout.write(frame(1, 'armed', 'subscribed'))
  expect(await next).toMatchObject({state: 'armed', reused: false, owner: h.ctx.thread.id})
  await h.cancel()
  expect(h.delivered).toHaveLength(1)
})

test('dispose has a bounded warning budget even when append never resolves', async () => {
  const h = await setup('hang'); const pending = h.arm()
  children[0].stdout.write(frame(1, 'armed', 'subscribed')); await pending
  const start = Date.now(); await h.dispose()
  expect(Date.now() - start).toBeLessThan(3000)
  expect(h.delivered).toHaveLength(1)
  expect(h.delivered[0].content).toContain('unloaded')
  expect(await h.list()).toEqual([])
  expect(children[0].stdout.destroyed).toBe(true)
})

test('concurrent rearm waits for retiring cancel or attention and reserves one new listener', async () => {
  for (const outcome of ['cancel', 'attention']) {
    const h = await setup(); const first = h.arm()
    const child = children.at(-1)!
    child.stdout.write(frame(1, 'armed', 'subscribed')); await first
    child.kill = () => true // hold exit to exercise the retiring-row window
    const cancelled = outcome === 'cancel' ? h.cancel() : undefined
    if (outcome === 'attention') child.stdout.write(frame(1, 'attention', 'done'))
    const count = children.length
    const next = h.arm(); const duplicate = h.arm()
    await flush(); expect(children).toHaveLength(count)
    child.signalCode = 'SIGTERM'; child.emit('exit')
    await flush(); expect(children).toHaveLength(count + 1)
    children.at(-1)!.stdout.write(frame(1, 'armed', 'subscribed'))
    expect(await next).toMatchObject({state: 'armed', reused: false})
    expect(await duplicate).toMatchObject({state: 'armed', reused: true})
    if (cancelled) await cancelled
    expect(h.delivered).toHaveLength(outcome === 'cancel' ? 0 : 1)
    await h.cancel()
  }
})

test('dispose warns about in-flight delivery and waits for a two-second receipt alongside cleanup', async () => {
  const h = await setup(async content => {
    if (!content.includes('unloaded')) return new Promise(() => {})
    await Bun.sleep(2100)
  })
  const first = h.arm(); children[0].stdout.write(frame(1, 'armed', 'subscribed')); await first
  children[0].stdout.write(frame(1, 'attention', 'done')); await flush()
  const second = h.arm(2); children[1].stdout.write(frame(2, 'armed', 'subscribed')); await second
  children[1].kill = () => true // cleanup consumes its full second; warning must start now
  const start = Date.now(); await h.dispose()
  expect(Date.now() - start).toBeLessThan(2900)
  expect(h.delivered).toHaveLength(2)
  expect(h.delivered[1].content).toContain(pane(1).block)
  expect(h.delivered[1].content).toContain(pane(2).block)
  expect(h.log()).toContain('dispose-append-receipt')
  expect(await h.list()).toEqual([])
})

test('exit before buffered final stdout preserves attention reason and existing exit', async () => {
  for (const armed of [true, false]) {
    const h = await setup(); const first = h.arm(); const child = children.at(-1)!
    if (armed) { child.stdout.write(frame(1, 'armed', 'subscribed')); await first }
    child.exitCode = 0; child.emit('exit', 0)
    await flush()
    child.stdout.end(frame(1, armed ? 'attention' : 'existing', armed ? 'done' : 'child_exited', {exit_code: 0}))
    await flush()
    if (armed) {
      expect(h.delivered).toHaveLength(1)
      expect(h.delivered[0].content).toContain('Rex doorbell: done.')
    } else {
      expect(await first).toMatchObject({state: 'existing', reason: 'child_exited'})
      expect(h.delivered).toHaveLength(0)
    }
  }
})

test('schema default injection cannot change a takeover timeout', async () => {
  const h = await setup(); const first = h.arm(1, {timeoutSeconds: 37})
  children[0].stdout.write(frame(1, 'armed', 'subscribed')); const original = await first
  h.ctx.thread.id = 'T-' + uuid(5)
  const schema = h.tools.rex_doorbell_arm.inputSchema.properties
  const filled: Record<string, unknown> = {takeover: true}
  for (const [name, value] of Object.entries<any>(schema)) if ('default' in value) filled[name] = value.default
  expect(await h.arm(1, filled)).toMatchObject({state: 'armed', reused: true, timeoutSeconds: 37, deadline: original.deadline})
})
