import { afterEach, expect, test } from 'bun:test'
import { spawn } from 'node:child_process'
import { chmodSync, copyFileSync, mkdirSync, mkdtempSync, realpathSync, rmSync, symlinkSync, writeFileSync } from 'node:fs'
import { tmpdir } from 'node:os'
import { resolve } from 'node:path'
import {
  defaultGetProcessStart, defaultInspectListener, defaultInspectWatcher,
  detectOwner, matchesRexListenerCmd,
} from '../rex-doorbell/cursor.ts'

// Unmocked process tests for defaultInspectWatcher, matchesRexListenerCmd, detectOwner,
// and the symlinked rex-doorbell-watch POSIX wrapper (including a full arm/list/reuse/cancel
// round-trip with a fake `rex` binary).
const cleanups: (() => void)[] = []
afterEach(() => { for (const cleanup of cleanups.splice(0)) cleanup() })

const uuid = (n: number) => `00000000-0000-0000-0000-${String(n).padStart(12, '0')}`
const pane = (n = 1) => ({session: 'session:' + uuid(1), block: 'block:' + uuid(n)})

test('defaultInspectWatcher validates all accepted arm flag placements and rejects decoys/wrong start times', async () => {
  const p = pane(1)
  // 1. Standard positional arm
  const livePos = spawn(process.execPath, ['-e', 'setInterval(()=>{}, 10000)', '/fake/cursor.ts', 'arm', p.session, p.block, '60'], {stdio: 'ignore'})
  cleanups.push(() => { try { livePos.kill('SIGKILL') } catch {} })
  // 2. Leading --timeout flag placement (accepted by parseArmArgs!)
  const liveFlagFirst = spawn(process.execPath, ['-e', 'setInterval(()=>{}, 10000)', '/fake/cursor.ts', 'arm', '--timeout', '60', p.session, p.block], {stdio: 'ignore'})
  cleanups.push(() => { try { liveFlagFirst.kill('SIGKILL') } catch {} })
  // 3. Interleaved --timeout flag placement (accepted by parseArmArgs!)
  const liveFlagMid = spawn(process.execPath, ['-e', 'setInterval(()=>{}, 10000)', '/fake/cursor.ts', 'arm', p.session, '--timeout=60', p.block], {stdio: 'ignore'})
  cleanups.push(() => { try { liveFlagMid.kill('SIGKILL') } catch {} })
  // 4. Decoy with `cancel` instead of `arm`
  const decoyCancel = spawn(process.execPath, ['-e', 'setInterval(()=>{}, 10000)', '/fake/cursor.ts', 'cancel', p.session, p.block], {stdio: 'ignore'})
  cleanups.push(() => { try { decoyCancel.kill('SIGKILL') } catch {} })
  // 5. Unrelated decoy
  const decoyOther = spawn(process.execPath, ['-e', 'setInterval(()=>{}, 10000)', 'unrelated'], {stdio: 'ignore'})
  cleanups.push(() => { try { decoyOther.kill('SIGKILL') } catch {} })

  await Bun.sleep(100)
  for (const child of [livePos, liveFlagFirst, liveFlagMid]) {
    const start = defaultGetProcessStart(child.pid!)
    expect(start).toBeTruthy()
    expect(defaultInspectWatcher({pid: child.pid!, session: p.session, block: p.block, processStart: start})).toBe('live')
    expect(defaultInspectWatcher({pid: child.pid!, session: p.session, block: p.block, processStart: 'wrong-start'})).toBe('dead')
  }
  expect(defaultInspectWatcher({pid: decoyCancel.pid!, session: p.session, block: p.block})).toBe('dead')
  expect(defaultInspectWatcher({pid: decoyOther.pid!, session: p.session, block: p.block})).toBe('dead')

  // Dead PID returns 'dead'
  livePos.kill('SIGKILL')
  await new Promise<void>(r => livePos.once('exit', () => r()))
  expect(defaultInspectWatcher({pid: livePos.pid!, session: p.session, block: p.block})).toBe('dead')
})

test('matchesRexListenerCmd and defaultInspectListener reject non-rex decoys and birth-time mismatches', () => {
  const p = pane(2)
  const valid = [
    '/opt/homebrew/bin/rex', '--autostart=false', '--timeout', '2s', 'do',
    '/Users/x/dotfiles/amp/plugins/rex-doorbell/listen.lua', '-s', p.session,
    '--for', '75s', '--fail-fast', '--args', JSON.stringify({session: p.session, block: p.block, seconds: 60}),
  ]
  expect(matchesRexListenerCmd(valid, p.session, p.block)).toBe(true)
  // Non-rex command mentioning listen.lua and the block ID MUST be rejected!
  expect(matchesRexListenerCmd(['/usr/bin/python3', 'worker.py', '--fixture', 'listen.lua', '--pane', p.block], p.session, p.block)).toBe(false)
  // Wrong session in --args MUST be rejected
  expect(matchesRexListenerCmd(valid, 'session:' + uuid(9), p.block)).toBe(false)

  // Birth-time mismatch returns 'dead'; missing captured birth identity or missing ps returns 'unknown'
  const fakePsOk = (_pid: number, fmt: string) => fmt === 'command=' ? valid.join(' ') : 'Thu Dec 24 06:00:00 2026'
  const noProc = () => undefined
  expect(defaultInspectListener({pid: process.pid, processStart: 'Thu Dec 24 06:00:00 2026'}, p.session, p.block, fakePsOk, undefined, noProc)).toBe('live')
  expect(defaultInspectListener({pid: process.pid, processStart: 'different-start'}, p.session, p.block, fakePsOk, undefined, noProc)).toBe('dead')
  expect(defaultInspectListener({pid: process.pid, processStart: undefined}, p.session, p.block, fakePsOk, undefined, noProc)).toBe('unknown')
  expect(defaultInspectListener({pid: process.pid, processStart: 'Thu Dec 24 06:00:00 2026'}, p.session, p.block, () => undefined, undefined, noProc)).toBe('unknown')
})

test('detectOwner prefers explicit override, skips cursorsandbox helpers, falls back to REX_BLOCK, else undefined', () => {
  const tree: Record<number, string> = {
    300: '200 /Users/x/.local/share/cursor-agent/versions/2026.12.23/cursorsandbox --run',
    200: '100 /Users/x/.local/bin/agent --disable-sigusr1 /Users/x/.local/share/cursor-agent/versions/2026.12.23/index.js --workspace /tmp',
    100: '1 /bin/zsh',
  }
  const fakePs = (pid: number) => tree[pid]

  expect(detectOwner({REX_DOORBELL_OWNER: 'custom-1'}, 300, fakePs)).toBe('custom-1')
  expect(detectOwner({CURSOR_CONVERSATION_ID: 'conv-42'}, 300, fakePs)).toBe('cursor-conv:conv-42')
  expect(detectOwner({}, 300, fakePs)).toBe('cursor-pid:200')
  expect(detectOwner({REX_BLOCK: pane(1).block}, 100, fakePs)).toBe(`rex-${pane(1).block}`)
  expect(detectOwner({}, 100, fakePs)).toBeUndefined()
  expect(() => detectOwner({REX_DOORBELL_OWNER: 'bad owner!'}, 100, fakePs)).toThrow('Invalid REX_DOORBELL_OWNER')
})

test('rex-doorbell-watch wrapper enforces 16-hop cap and Node 22.18/23.6/24+ gates', async () => {
  const root = realpathSync(mkdtempSync(resolve(tmpdir(), 'doorbell-cursor-real-')))
  cleanups.push(() => rmSync(root, {recursive: true, force: true}))
  const dir = resolve(root, 'amp/plugins/rex-doorbell')
  const binDir = resolve(root, 'bin')
  mkdirSync(dir, {recursive: true})
  mkdirSync(binDir, {recursive: true})
  for (const file of ['cursor.ts', 'core.ts', 'rex-doorbell-watch', 'listen.lua']) {
    copyFileSync(resolve(import.meta.dir, '../rex-doorbell', file), resolve(dir, file))
  }
  chmodSync(resolve(dir, 'rex-doorbell-watch'), 0o755)
  const link = resolve(binDir, 'rex-doorbell-watch')
  symlinkSync(resolve(dir, 'rex-doorbell-watch'), link)

  // 1. Symlink hop cap (18 hops > wrapper's 16-hop limit, below macOS kernel MAXSYMLINKS=32)
  let prev = resolve(dir, 'rex-doorbell-watch')
  for (let i = 0; i < 18; i++) {
    const next = resolve(binDir, `hop-${i}`)
    symlinkSync(prev, next)
    prev = next
  }
  const hopRes = Bun.spawnSync([prev, '--help'], {stdout: 'pipe', stderr: 'pipe'})
  expect(hopRes.exitCode).toBe(1)
  expect(new TextDecoder().decode(hopRes.stderr)).toContain('hop limit')

  // 2. Bun & real Node --help paths with zero stderr warnings
  const bunRes = Bun.spawnSync([link, '--help'], {stdout: 'pipe', stderr: 'pipe'})
  expect(bunRes.exitCode).toBe(0)
  expect(new TextDecoder().decode(bunRes.stderr)).toBe('')

  const nodePath = Bun.which('node')
  if (nodePath) {
    const nodeOnly = resolve(root, 'node-only')
    mkdirSync(nodeOnly, {recursive: true})
    symlinkSync(nodePath, resolve(nodeOnly, 'node'))
    const nodeRes = Bun.spawnSync([link, '--help'], {
      stdout: 'pipe', stderr: 'pipe', env: {...process.env, PATH: `${nodeOnly}:/usr/bin:/bin`},
    })
    expect(nodeRes.exitCode).toBe(0)
    expect(new TextDecoder().decode(nodeRes.stderr)).toBe('')
  }

  // 3. Node release-line version gate: reject 22.17.0 & 23.5.0, accept 22.18.0 & 23.6.0
  for (const [ver, shouldAccept] of [['22.17.0', false], ['23.5.0', false], ['22.18.0', true], ['23.6.0', true]] as const) {
    const fakeNodeDir = resolve(root, `node-${ver}`)
    mkdirSync(fakeNodeDir, {recursive: true})
    const fakeNode = resolve(fakeNodeDir, 'node')
    writeFileSync(fakeNode, `#!/bin/sh
if [ "$1" = "-p" ]; then echo "${ver}"; exit 0; fi
echo "ACCEPTED_NODE_${ver}"
exit 0
`)
    chmodSync(fakeNode, 0o755)
    const res = Bun.spawnSync([link, '--help'], {
      stdout: 'pipe', stderr: 'pipe', env: {...process.env, PATH: `${fakeNodeDir}:/usr/bin:/bin`},
    })
    if (shouldAccept) {
      expect(res.exitCode).toBe(0)
      expect(new TextDecoder().decode(res.stdout)).toContain(`ACCEPTED_NODE_${ver}`)
    } else {
      expect(res.exitCode).toBe(127)
      expect(new TextDecoder().decode(res.stderr)).toContain('22.18')
    }
  }
})

test('rex-doorbell-watch runs full arm/list/reuse/cancel round-trip end-to-end through symlink with fake rex', async () => {
  const root = realpathSync(mkdtempSync(resolve(tmpdir(), 'doorbell-cursor-e2e-')))
  cleanups.push(() => rmSync(root, {recursive: true, force: true}))
  const dir = resolve(root, 'amp/plugins/rex-doorbell')
  const binDir = resolve(root, 'bin')
  mkdirSync(dir, {recursive: true})
  mkdirSync(binDir, {recursive: true})
  for (const file of ['cursor.ts', 'core.ts', 'rex-doorbell-watch', 'listen.lua']) {
    copyFileSync(resolve(import.meta.dir, '../rex-doorbell', file), resolve(dir, file))
  }
  chmodSync(resolve(dir, 'rex-doorbell-watch'), 0o755)
  const link = resolve(binDir, 'rex-doorbell-watch')
  symlinkSync(resolve(dir, 'rex-doorbell-watch'), link)

  const fakeRexDir = resolve(root, 'fake-rex')
  mkdirSync(fakeRexDir, {recursive: true})
  const fakeRex = resolve(fakeRexDir, 'rex')
  writeFileSync(fakeRex, `#!/bin/sh
printf '{"kind":"armed","reason":"subscribed","baseline_state":"working","session":"%s","block":"%s"}\\n' "$FAKE_SESSION" "$FAKE_BLOCK"
trap 'exit 0' TERM INT
while :; do sleep 1; done
`)
  chmodSync(fakeRex, 0o755)

  const p = pane(7)
  const env = {
    ...process.env,
    PATH: `${fakeRexDir}:${process.env.PATH}`,
    REX_DOORBELL_OWNER: 'cursor-test-real',
    FAKE_SESSION: p.session,
    FAKE_BLOCK: p.block,
  }
  const watcher = spawn(link, ['arm', '--timeout', '60', p.session, p.block], {env, stdio: ['ignore', 'pipe', 'pipe']})
  cleanups.push(() => { try { watcher.kill('SIGKILL') } catch {} })

  const armedLine = await new Promise<string>((resolveLine, rejectLine) => {
    let buf = ''
    const timer = setTimeout(() => rejectLine(new Error('Timed out waiting for armed line')), 5000)
    watcher.stdout.on('data', chunk => {
      buf += String(chunk)
      const nl = buf.indexOf('\n')
      if (nl !== -1) { clearTimeout(timer); resolveLine(buf.slice(0, nl)) }
    })
    watcher.on('exit', code => { clearTimeout(timer); rejectLine(new Error(`Watcher exited early: ${code}`)) })
  })
  expect(JSON.parse(armedLine)).toMatchObject({state: 'armed', baselineState: 'working', watcherPid: watcher.pid})

  const listRes = Bun.spawnSync([link, 'list'], {env, stdout: 'pipe', stderr: 'pipe'})
  expect(listRes.exitCode).toBe(0)
  expect(JSON.parse(new TextDecoder().decode(listRes.stdout))).toEqual([
    expect.objectContaining({session: p.session, block: p.block, pid: watcher.pid, state: 'armed'}),
  ])

  const dupRes = Bun.spawnSync([link, 'arm', p.session, p.block], {env, stdout: 'pipe', stderr: 'pipe'})
  expect(dupRes.exitCode).toBe(0)
  expect(JSON.parse(new TextDecoder().decode(dupRes.stdout))).toMatchObject({
    state: 'armed', reused: true, alreadyArmed: true, pid: watcher.pid,
  })

  let watcherOut = ''
  watcher.stdout.on('data', chunk => { watcherOut += String(chunk) })
  const cancelRes = Bun.spawnSync([link, 'cancel', p.session, p.block], {env, stdout: 'pipe', stderr: 'pipe'})
  expect(cancelRes.exitCode).toBe(0)
  expect(JSON.parse(new TextDecoder().decode(cancelRes.stdout))).toMatchObject({
    state: 'cancelled', watcherPid: watcher.pid,
  })
  const exitCode = await new Promise<number | null>(r => watcher.once('exit', code => r(code)))
  expect(exitCode).toBe(143)
  expect(watcherOut).toContain('"selfCancelled":true')

  const listAfter = Bun.spawnSync([link, 'list'], {env, stdout: 'pipe', stderr: 'pipe'})
  expect(listAfter.exitCode).toBe(0)
  expect(JSON.parse(new TextDecoder().decode(listAfter.stdout))).toEqual([])
})
