import { afterEach, expect, mock, test } from 'bun:test'
import { EventEmitter } from 'node:events'
import { PassThrough } from 'node:stream'
import { chmodSync, copyFileSync, existsSync, mkdirSync, mkdtempSync, readFileSync, realpathSync, rmSync, symlinkSync, writeFileSync } from 'node:fs'
import { tmpdir } from 'node:os'
import { resolve } from 'node:path'

// Cursor CLI adapter, offline unit tests: mocked child_process.spawn, no Rex server or Cursor host.
// Real-process tests for defaultInspectWatcher, matchesRexListenerCmd, detectOwner, and the wrapper
// live in rex-doorbell-cursor-real.test.ts.
class FakeChild extends EventEmitter {
  pid = 4242
  exitCode: number | null = null
  signalCode: string | null = null
  stdout = new PassThrough()
  stderr = new PassThrough()
  kill() {
    queueMicrotask(() => {
      this.signalCode = 'SIGTERM'
      this.emit('exit')
      this.stdout.end()
      this.emit('close')
    })
    return true
  }
}

let children: FakeChild[] = []
let commands: string[][] = []
mock.module('node:child_process', () => ({
  spawn: (command: string, args: string[]) => {
    commands.push([command, ...args])
    const child = new FakeChild()
    children.push(child)
    return child
  },
  execFileSync: () => '',
}))

const cleanups: (() => void)[] = []
afterEach(() => {
  for (const cleanup of cleanups.splice(0)) cleanup()
  children = []
  commands = []
})

const uuid = (n: number) => `00000000-0000-0000-0000-${String(n).padStart(12, '0')}`
const pane = (n = 1) => ({session: 'session:' + uuid(1), block: 'block:' + uuid(n)})
const frame = (n: number, kind: string, reason: string, extra = {}) =>
  JSON.stringify({...pane(n), kind, reason, ...extra}) + '\n'
const tick = () => new Promise(resolveTick => setImmediate(resolveTick))

async function setup(owner = 'cursor-pid:1000', pid = 5001) {
  const root = realpathSync(mkdtempSync(resolve(tmpdir(), 'doorbell-cursor-')))
  const dir = resolve(root, 'amp/plugins/rex-doorbell')
  mkdirSync(dir, {recursive: true})
  mkdirSync(resolve(root, 'bin'))
  for (const file of ['cursor.ts', 'core.ts', 'rex-doorbell-watch']) {
    copyFileSync(resolve(import.meta.dir, '../rex-doorbell', file), resolve(dir, file))
  }
  chmodSync(resolve(dir, 'rex-doorbell-watch'), 0o755)
  const tsLink = resolve(root, 'bin/cursor-link.ts')
  symlinkSync(resolve(dir, 'cursor.ts'), tsLink)
  cleanups.push(() => rmSync(root, {recursive: true, force: true}))

  const mod = await import(tsLink)
  const livePids = new Map<number, string>() // pid -> block or 'listen.lua'
  const unknownPids = new Set<number>()
  const listenerMap = new Map<number, {pid: number, processStart?: string}[]>()
  const signalsSent: {pid: number, signal: NodeJS.Signals | 0}[] = []
  let activeSigHandler: ((sig: NodeJS.Signals) => void) | undefined

  const run = (argv: string[], overrides: Record<string, unknown> = {}) => {
    let out = ''
    let err = ''
    const code = mod.runCursorCli(argv, {
      owner,
      pid,
      stdout: (t: string) => { out += t },
      stderr: (t: string) => { err += t },
      getProcessStart: () => 'start-1',
      inspectWatcher: (rec: {pid: number, block: string}) => {
        if (unknownPids.has(rec.pid)) return 'unknown'
        return livePids.get(rec.pid) === rec.block ? 'live' : 'dead'
      },
      findListeners: (wpid: number) => listenerMap.get(wpid) ?? [],
      inspectListener: (l: {pid: number}) => {
        if (unknownPids.has(l.pid)) return 'unknown'
        return livePids.has(l.pid) ? 'live' : 'dead'
      },
      signalProcess: (targetPid: number, signal: NodeJS.Signals | 0) => {
        signalsSent.push({pid: targetPid, signal})
        if (signal === 0 && !livePids.has(targetPid)) throw Object.assign(new Error('ESRCH'), {code: 'ESRCH'})
        if (signal === 'SIGTERM' || signal === 'SIGKILL') livePids.delete(targetPid)
      },
      sleep: async () => { await tick() },
      registerSignals: (handler: (sig: NodeJS.Signals) => void) => {
        activeSigHandler = handler
        return () => { if (activeSigHandler === handler) activeSigHandler = undefined }
      },
      ...overrides,
    })
    return {
      code,
      stdout: () => out,
      stderr: () => err,
      triggerSignal: (sig: NodeJS.Signals) => activeSigHandler?.(sig),
    }
  }

  return {
    root, dir, mod, livePids, unknownPids, listenerMap, signalsSent, run,
    stateDir: resolve(root, '.amp/in/rex-doorbell-cursor'),
    logFile: resolve(root, '.amp/in/rex-doorbell-cursor.jsonl'),
    log: () => readFileSync(resolve(root, '.amp/in/rex-doorbell-cursor.jsonl'), 'utf8'),
  }
}

test('symlinked load resolves listen.lua, log and state dir beside real source', async () => {
  const h = await setup()
  h.livePids.set(5001, pane(1).block)
  const proc = h.run(['arm', pane(1).session, pane(1).block, '30'])
  await tick()
  expect(commands[0].slice(0, 5)).toEqual(['rex', '--autostart=false', '--timeout', '2s', 'do'])
  expect(commands[0][5]).toBe(resolve(h.dir, 'listen.lua'))
  expect(commands[0].slice(6, 11)).toEqual(['-s', pane(1).session, '--for', '45s', '--fail-fast'])
  children[0].stdout.write(frame(1, 'armed', 'subscribed', {baseline_state: 'working'}))
  await tick()
  const armedLine = JSON.parse(proc.stdout().trim())
  expect(armedLine).toMatchObject({state: 'armed', baselineState: 'working', watcherPid: 5001, reused: false})

  const listed = h.run(['list'])
  expect(await listed.code).toBe(0)
  expect(JSON.parse(listed.stdout())).toEqual([
    expect.objectContaining({session: pane(1).session, block: pane(1).block, owner: 'cursor-pid:1000', pid: 5001, state: 'armed', baselineState: 'working'}),
  ])

  children[0].stdout.write(frame(1, 'attention', 'child_exited', {exit_code: 3}))
  expect(await proc.code).toBe(0)
  expect(proc.stdout()).toContain('Rex doorbell: child_exited.')
  expect(proc.stdout()).toContain('Root exit code: 3')
  expect(proc.stdout()).toContain('"state":"attention"')
  expect(children[0].signalCode).toBe('SIGTERM')
  expect(h.log()).toContain('"event":"append-receipt"')
  const afterList = h.run(['list'])
  expect(await afterList.code).toBe(0)
  expect(JSON.parse(afterList.stdout())).toEqual([])
})

test('existing, unarmed, coverage_lost and timeout outcomes', async () => {
  const h = await setup()
  const ex = h.run(['arm', pane(1).session, pane(1).block])
  await tick()
  children[0].stdout.write(frame(1, 'existing', 'child_exited', {exit_code: 0}))
  expect(await ex.code).toBe(0)
  expect(JSON.parse(ex.stdout())).toMatchObject({state: 'existing', reason: 'child_exited'})

  const un = h.run(['arm', pane(2).session, pane(2).block])
  await tick()
  children[1].stdout.write('not json\n')
  expect(await un.code).toBe(1)
  expect(JSON.parse(un.stdout())).toMatchObject({state: 'unarmed', reason: 'coverage_lost'})

  const cov = h.run(['arm', pane(3).session, pane(3).block])
  await tick()
  children[2].stdout.write(frame(3, 'armed', 'subscribed'))
  await tick()
  children[2].stdout.emit('error', new Error('EIO'))
  expect(await cov.code).toBe(0)
  expect(cov.stdout()).toContain('Rex doorbell: coverage_lost.')

  const to = h.run(['arm', pane(4).session, pane(4).block, '--timeout', '1'])
  await tick()
  children[3].stdout.write(frame(4, 'armed', 'subscribed'))
  await Bun.sleep(1100)
  expect(await to.code).toBe(0)
  expect(to.stdout()).toContain('Rex doorbell: timeout.')
})

test('duplicate arm waits for starting readiness and real cancel-induced retiring cleanup', async () => {
  const h = await setup('cursor-pid:1000', 5001)
  h.livePids.set(5001, pane(1).block)
  const first = h.run(['arm', pane(1).session, pane(1).block, '60'])
  await tick()

  // While first is still `starting`, a duplicate arm waits until armed.
  const dupWhileStarting = h.run(['arm', pane(1).session, pane(1).block], {pid: 5002})
  await tick()
  children[0].stdout.write(frame(1, 'armed', 'subscribed', {baseline_state: 'idle'}))
  expect(await dupWhileStarting.code).toBe(0)
  expect(JSON.parse(dupWhileStarting.stdout())).toMatchObject({
    state: 'armed', reused: true, alreadyArmed: true, pid: 5001, baselineState: 'idle',
  })
  expect(children).toHaveLength(1)

  // Timeout mismatch and cross-host arm fail
  const diffTimeout = h.run(['arm', pane(1).session, pane(1).block, '120'], {pid: 5003})
  expect(await diffTimeout.code).toBe(1)
  expect(diffTimeout.stderr()).toContain('different timeout')

  const otherHost = h.run(['arm', pane(1).session, pane(1).block], {owner: 'cursor-pid:2000', pid: 5004})
  expect(await otherHost.code).toBe(1)
  expect(otherHost.stderr()).toContain('Registration owned by cursor-pid:1000')

  // Production cancel sets `state: 'retiring'` BEFORE signalling; a concurrent re-arm waits for
  // teardown instead of returning stale `alreadyArmed: true`, then reserves a fresh listener!
  let holdFirstAlive = true
  const cancelCall = h.run(['cancel', pane(1).session, pane(1).block], {
    pid: 5099,
    signalProcess: (targetPid: number, sig: NodeJS.Signals | 0) => {
      h.signalsSent.push({pid: targetPid, signal: sig})
      if (sig === 0 && !h.livePids.has(targetPid)) throw Object.assign(new Error('ESRCH'), {code: 'ESRCH'})
      if (sig === 'SIGTERM' && targetPid === 5001) {
        // Trigger first watcher's real signal handler asynchronously after a tick
        setImmediate(() => {
          if (!holdFirstAlive) return
          holdFirstAlive = false
          first.triggerSignal('SIGTERM')
          void first.code.then(() => { h.livePids.delete(5001) })
        })
      }
    },
  })
  await tick()
  h.livePids.set(5005, pane(1).block)
  const rearm = h.run(['arm', pane(1).session, pane(1).block, '60'], {pid: 5005})
  expect(await cancelCall.code).toBe(0)
  expect(await first.code).toBe(143)
  expect(first.stdout()).toContain('"selfCancelled":true')
  // Rearm waited for retirement and spawned a fresh listener (children[1])
  for (let i = 0; i < 6 && children.length < 2; i++) await tick()
  expect(children).toHaveLength(2)
  children[1].stdout.write(frame(1, 'armed', 'subscribed'))
  await tick()
  expect(JSON.parse(rearm.stdout().trim())).toMatchObject({state: 'armed', reused: false, watcherPid: 5005})
  rearm.triggerSignal('SIGTERM')
  expect(await rearm.code).toBe(143)
})

test('armed write never reverts retiring state or drops cancelReason; self --takeover stays selfCancelled', async () => {
  const h = await setup('cursor-pid:1000', 5201)
  h.livePids.set(5201, pane(1).block)
  const proc = h.run(['arm', pane(1).session, pane(1).block, '60'])
  await tick()

  // Same owner runs `cancel --takeover` while watcher is still `starting`: marks retiring + takeover:false
  const cancelSameOwner = h.run(['cancel', pane(1).session, pane(1).block, '--takeover'], {
    pid: 5299,
    signalProcess: (targetPid: number, sig: NodeJS.Signals | 0) => {
      if (sig === 0 && !h.livePids.has(targetPid)) throw Object.assign(new Error('ESRCH'), {code: 'ESRCH'})
      if (sig === 'SIGTERM') {
        // Race: armed frame arrives right as SIGTERM is delivered!
        children[0].stdout.write(frame(1, 'armed', 'subscribed'))
        setImmediate(() => {
          proc.triggerSignal('SIGTERM')
          void proc.code.then(() => { h.livePids.delete(5201) })
        })
      }
    },
  })
  expect(await cancelSameOwner.code).toBe(0)
  expect(await proc.code).toBe(143)
  // Must NOT print `armed`, and self --takeover must produce selfCancelled:true (not takeover warning)
  expect(proc.stdout()).not.toContain('"state":"armed"')
  expect(proc.stdout()).toContain('"selfCancelled":true')
  expect(proc.stdout()).not.toContain('Rex doorbell:')
})

test('stray signal vs self-cancel vs takeover-cancel produce distinct selfCancelled notices', async () => {
  // 1. Stray SIGTERM (no cancelReason marker) -> coverage_lost warning + selfCancelled: false
  const h = await setup('cursor-pid:1000', 5101)
  h.livePids.set(5101, pane(1).block)
  const stray = h.run(['arm', pane(1).session, pane(1).block, '60'])
  await tick()
  children[0].stdout.write(frame(1, 'armed', 'subscribed'))
  await tick()
  stray.triggerSignal('SIGTERM')
  expect(await stray.code).toBe(143)
  expect(stray.stdout()).toContain('Rex doorbell: coverage_lost (watcher terminated by SIGTERM)')
  expect(stray.stdout()).toContain('"selfCancelled":false')

  // 2. Takeover cancel by another host -> takeover warning + selfCancelled: false, takeover: true
  h.livePids.set(5103, pane(3).block)
  const taken = h.run(['arm', pane(3).session, pane(3).block, '60'], {pid: 5103})
  await tick()
  children[1].stdout.write(frame(3, 'armed', 'subscribed'))
  await tick()
  const takeoverCancel = h.run(['cancel', pane(3).session, pane(3).block, '--takeover'], {
    owner: 'cursor-pid:2000',
    pid: 5199,
    signalProcess: (targetPid: number, sig: NodeJS.Signals | 0) => {
      if (sig === 0 && !h.livePids.has(targetPid)) throw Object.assign(new Error('ESRCH'), {code: 'ESRCH'})
      if (sig === 'SIGTERM') {
        taken.triggerSignal('SIGTERM')
        void taken.code.then(() => { h.livePids.delete(5103) })
      }
    },
  })
  expect(await takeoverCancel.code).toBe(0)
  expect(await taken.code).toBe(143)
  expect(taken.stdout()).toContain('cancelled by cursor-pid:2000 (takeover)')
  expect(taken.stdout()).toContain('"selfCancelled":false')
  expect(taken.stdout()).toContain('"takeover":true')
})

test('unknown liveness and unreadable state files fail closed across list, arm and cancel', async () => {
  const h = await setup('cursor-pid:1000', 6001)
  mkdirSync(h.stateDir, {recursive: true})
  const p1 = resolve(h.stateDir, `${uuid(1)}_${uuid(1)}.json`)
  const pCorrupt = resolve(h.stateDir, `${uuid(1)}_${uuid(9)}.json`)
  writeFileSync(p1, JSON.stringify({
    token: 'tok-unknown', session: pane(1).session, block: pane(1).block, owner: 'cursor-pid:1000',
    pid: 6050, state: 'armed', timeoutSeconds: 60, deadline: new Date().toISOString(), startedAt: new Date().toISOString(),
  }))
  writeFileSync(pCorrupt, '{corrupt')
  h.unknownPids.add(6050)

  const listed = h.run(['list'])
  expect(await listed.code).toBe(0)
  expect(JSON.parse(listed.stdout())).toEqual([expect.objectContaining({pid: 6050, liveness: 'unknown'})])
  expect(existsSync(p1)).toBe(true)
  expect(existsSync(pCorrupt)).toBe(true)

  // Unknown liveness refuses arm & cancel
  const armUnknown = h.run(['arm', pane(1).session, pane(1).block])
  expect(await armUnknown.code).toBe(1)
  expect(armUnknown.stderr()).toContain('Cannot verify liveness')

  const cancelUnknown = h.run(['cancel', pane(1).session, pane(1).block])
  expect(await cancelUnknown.code).toBe(1)
  expect(cancelUnknown.stderr()).toContain('Cannot verify watcher PID 6050')

  // Unreadable/corrupt state file fails closed on BOTH arm and cancel (never treated as absent!)
  const armCorrupt = h.run(['arm', pane(9).session, pane(9).block])
  expect(await armCorrupt.code).toBe(1)
  expect(armCorrupt.stderr()).toContain('Unreadable state file')
  expect(existsSync(pCorrupt)).toBe(true)

  const cancelCorrupt = h.run(['cancel', pane(9).session, pane(9).block])
  expect(await cancelCorrupt.code).toBe(1)
  expect(cancelCorrupt.stderr()).toContain('Unreadable state file')
  expect(existsSync(pCorrupt)).toBe(true)

  // Parseable JSON with invalid schema (non-string processStart) or pane mismatch also fails closed!
  const pBadSchema = resolve(h.stateDir, `${uuid(1)}_${uuid(10)}.json`)
  writeFileSync(pBadSchema, JSON.stringify({
    token: 'tok-bad', session: pane(10).session, block: pane(10).block, owner: 'cursor-pid:1000',
    pid: 6060, processStart: 42, state: 'armed', timeoutSeconds: 60, deadline: '2026-12-25T00:00:00Z', startedAt: '2026-12-24T00:00:00Z',
  }))
  const armBadSchema = h.run(['arm', pane(10).session, pane(10).block])
  expect(await armBadSchema.code).toBe(1)
  expect(armBadSchema.stderr()).toContain('Unreadable state file')

  const pMismatch = resolve(h.stateDir, `${uuid(1)}_${uuid(11)}.json`)
  writeFileSync(pMismatch, JSON.stringify({
    token: 'tok-mis', session: pane(11).session, block: pane(12).block, owner: 'cursor-pid:1000',
    pid: 6061, state: 'armed', timeoutSeconds: 60, deadline: '2026-12-25T00:00:00Z', startedAt: '2026-12-24T00:00:00Z',
  }))
  const armMismatch = h.run(['arm', pane(11).session, pane(11).block])
  expect(await armMismatch.code).toBe(1)
  expect(armMismatch.stderr()).toContain('pane mismatch')
})

test('withPaneLock reclaims dead-holder stale lock atomically without allowing simultaneous critical sections', async () => {
  const h = await setup('cursor-pid:1000', 6100)
  mkdirSync(h.stateDir, {recursive: true})
  const lockDir = resolve(h.stateDir, `${uuid(1)}_${uuid(1)}.lock`)
  mkdirSync(lockDir, {mode: 0o700})
  writeFileSync(resolve(lockDir, 'owner.json'), JSON.stringify({pid: 99999, token: 'dead-tok', at: Date.now()}))

  const liveLockPids = new Set<number>([6101, 6102])
  const sig = (p: number, s: NodeJS.Signals | 0) => {
    if (s === 0 && !liveLockPids.has(p)) throw Object.assign(new Error('ESRCH'), {code: 'ESRCH'})
  }
  let inCritical = 0
  let maxConcurrent = 0
  const enter = (who: number) => h.mod.withPaneLock(
    h.stateDir, pane(1).session, pane(1).block, who, sig,
    () => new Promise<void>(r => setTimeout(r, 10)),
    2000,
    async () => {
      inCritical++
      maxConcurrent = Math.max(maxConcurrent, inCritical)
      await new Promise<void>(r => setTimeout(r, 25))
      inCritical--
      return who
    },
  )
  const results = await Promise.all([enter(6101), enter(6102)])
  expect(results.sort()).toEqual([6101, 6102])
  expect(maxConcurrent).toBe(1)
  expect(existsSync(lockDir)).toBe(false)
})

test('cancel escalates SIGKILL to both watcher and verified listen.lua child; treats unknown listener as uncertain', async () => {
  const h = await setup('cursor-pid:1000', 7001)
  mkdirSync(h.stateDir, {recursive: true})
  const p1 = resolve(h.stateDir, `${uuid(1)}_${uuid(1)}.json`)
  const p2 = resolve(h.stateDir, `${uuid(1)}_${uuid(2)}.json`)
  writeFileSync(p1, JSON.stringify({
    token: 'tok-1', session: pane(1).session, block: pane(1).block, owner: 'cursor-pid:1000',
    pid: 7001, state: 'armed', timeoutSeconds: 60, deadline: new Date().toISOString(), startedAt: new Date().toISOString(),
  }))
  writeFileSync(p2, JSON.stringify({
    token: 'tok-2', session: pane(2).session, block: pane(2).block, owner: 'cursor-pid:2000',
    pid: 7002, state: 'armed', timeoutSeconds: 60, deadline: new Date().toISOString(), startedAt: new Date().toISOString(),
  }))
  h.livePids.set(7001, pane(1).block)
  h.livePids.set(7002, pane(2).block)
  h.livePids.set(7102, 'listen.lua')
  h.listenerMap.set(7002, [{pid: 7102, processStart: 'lstart-7102'}])

  // Cross-owner cancel refused without --takeover
  const denied = h.run(['cancel', pane(2).session, pane(2).block])
  expect(await denied.code).toBe(1)
  expect(denied.stderr()).toContain('Registration owned by cursor-pid:2000')

  // Cross-owner cancel with --takeover: ignore SIGTERM, verify SIGKILL hits BOTH 7002 and child 7102
  const killed: number[] = []
  const takeover = h.run(['cancel', pane(2).session, pane(2).block, '--takeover'], {
    signalProcess: (targetPid: number, sig: NodeJS.Signals | 0) => {
      h.signalsSent.push({pid: targetPid, signal: sig})
      if (sig === 0 && !h.livePids.has(targetPid)) throw Object.assign(new Error('ESRCH'), {code: 'ESRCH'})
      if (sig === 'SIGKILL') { killed.push(targetPid); h.livePids.delete(targetPid) }
    },
  })
  expect(await takeover.code).toBe(0)
  expect(killed).toContain(7002)
  expect(killed).toContain(7102)
  expect(JSON.parse(takeover.stdout())).toMatchObject({state: 'cancelled', watcherPid: 7002})
  expect(existsSync(p2)).toBe(false)

  // Unknown listener identity -> refuses to SIGKILL unknown PID and fails with Cleanup uncertain
  h.listenerMap.set(7001, [{pid: 7101, processStart: 'lstart-7101'}])
  h.unknownPids.add(7101)
  const uncertain = h.run(['cancel', pane(1).session, pane(1).block])
  expect(await uncertain.code).toBe(1)
  expect(uncertain.stderr()).toContain('Cleanup uncertain')
  expect(h.signalsSent.some(s => s.pid === 7101 && s.signal === 'SIGKILL')).toBe(false)
  expect(existsSync(p1)).toBe(true)
})

test('post-spawn state-write error cancels armed doorbell listener before exiting', async () => {
  const h = await setup('cursor-pid:1000', 8001)
  const proc = h.run(['arm', pane(1).session, pane(1).block])
  await tick()
  const p1 = resolve(h.stateDir, `${uuid(1)}_${uuid(1)}.json`)
  const rec = JSON.parse(readFileSync(p1, 'utf8'))
  writeFileSync(p1, JSON.stringify({...rec, token: 'someone-elses-token'}))
  children[0].stdout.write(frame(1, 'armed', 'subscribed'))
  expect(await proc.code).toBe(1)
  expect(proc.stderr()).toContain('ownership lost')
  expect(children[0].signalCode).toBe('SIGTERM')
  expect(JSON.parse(readFileSync(p1, 'utf8')).token).toBe('someone-elses-token')
})

test('missing detectable owner fails clearly instead of using ephemeral ppid', async () => {
  const h = await setup()
  const res = h.run(['list'], {owner: undefined, env: {}, ppid: 99999, readPs: () => undefined})
  expect(await res.code).toBe(1)
  expect(res.stderr()).toContain('Cannot determine a stable host owner')
})

test('CLI validation and help output', async () => {
  const h = await setup()
  const help = h.run(['--help'])
  expect(await help.code).toBe(0)
  expect(help.stdout()).toContain('rex-doorbell-watch arm')

  expect(await h.run([]).code).toBe(2)
  expect(await h.run(['bogus']).code).toBe(2)
  expect(await h.run(['arm', 'bad-session', pane(1).block]).code).toBe(2)
  expect(await h.run(['arm', pane(1).session, pane(1).block, '0']).code).toBe(2)
  expect(await h.run(['arm', pane(1).session, pane(1).block, '604801']).code).toBe(2)
  expect(await h.run(['arm', pane(1).session, pane(1).block, '10', '--timeout', '20']).code).toBe(2)
  expect(await h.run(['list', '--bogus']).code).toBe(2)
})
