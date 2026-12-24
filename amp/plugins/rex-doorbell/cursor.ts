// Cursor agent CLI adapter for rex-doorbell. Shares core.ts and listen.lua with the Amp
// (index.ts) and Pi (pi.ts) adapters.
//
// Cursor Agent has no in-process TypeScript extension wake API; instead, its Shell tool natively
// wakes an idle TUI via backgroundWorkRegistry when a backgrounded command exits. Run
// `rex-doorbell-watch arm <session> <block> [timeoutSeconds]` via Shell(block_until_ms: 2000):
//   - prints the `armed` JSON line (with baselineState) before Cursor backgrounds it,
//   - exits immediately on `existing` (exit 0) or `unarmed` (exit 1) with no background task,
//   - prints the standard `Rex doorbell: <reason>...` attention line and exits 0 on attention,
//     which wakes the idle Cursor session natively without PTY injection or polling.
import { execFileSync } from 'node:child_process'
import { randomUUID } from 'node:crypto'
import {
  mkdirSync, readdirSync, readFileSync, realpathSync, renameSync, rmSync, rmdirSync,
  statSync, unlinkSync, writeFileSync,
} from 'node:fs'
import { resolve } from 'node:path'
import { fileURLToPath } from 'node:url'
import { createDoorbell, here, id } from './core.ts'

const ownerPattern = /^[A-Za-z0-9][A-Za-z0-9._:-]{0,127}$/
const sessionRe = new RegExp(`^session:${id}$`)
const blockRe = new RegExp(`^block:${id}$`)

export type Liveness = 'live' | 'dead' | 'unknown'

export type CancelReason = {
  cancelledBy: string
  takeover: boolean
}

export type ListenerIdentity = {
  pid: number
  processStart?: string
}

export type StateRecord = {
  token: string
  session: string
  block: string
  owner: string
  pid: number
  processStart?: string
  state: string
  timeoutSeconds: number
  deadline: string
  baselineState?: string
  startedAt: string
  cancelReason?: CancelReason
}

type StateRead =
  | {kind: 'missing'}
  | {kind: 'ok', record: StateRecord}
  | {kind: 'unreadable', error: string}

export type CursorDeps = {
  logFile?: string
  stateDir?: string
  owner?: string
  pid?: number
  env?: NodeJS.ProcessEnv
  ppid?: number
  stdout?: (text: string) => void
  stderr?: (text: string) => void
  readPs?: (pid: number, format: string) => string | undefined
  inspectWatcher?: (record: Pick<StateRecord, 'pid' | 'session' | 'block' | 'processStart'>) => Liveness
  getProcessStart?: (pid: number) => string | undefined
  findListeners?: (watcherPid: number, session: string, block: string) => ListenerIdentity[]
  inspectListener?: (listener: ListenerIdentity, session: string, block: string) => Liveness
  signalProcess?: (pid: number, signal: NodeJS.Signals | 0) => void
  sleep?: (ms: number) => Promise<void>
  registerSignals?: (handler: (sig: NodeJS.Signals) => void) => () => void
  lockTimeoutMs?: number
  startupWaitMs?: number
  retireWaitMs?: number
}

const defaultSleep = (ms: number) => new Promise<void>(resolveSleep => { setTimeout(resolveSleep, ms) })

function cleanPsEnv(): NodeJS.ProcessEnv {
  const env = {...process.env, LC_ALL: 'C', TZ: 'UTC'}
  delete env.COLUMNS
  delete env.LINES
  return env
}

export function defaultReadPs(pid: number, format: string): string | undefined {
  try {
    return execFileSync('ps', ['-ww', '-p', String(pid), '-o', format], {
      encoding: 'utf8',
      timeout: 1000,
      env: cleanPsEnv(),
      stdio: ['ignore', 'pipe', 'ignore'],
    }).trim()
  } catch {
    return undefined
  }
}

function readProcCmdlineTokens(pid: number): string[] | undefined {
  if (process.platform !== 'linux') return undefined
  try {
    const raw = readFileSync(`/proc/${pid}/cmdline`, 'utf8')
    if (!raw) return undefined
    return raw.split('\0').filter(Boolean)
  } catch {
    return undefined
  }
}

function readProcStartTime(pid: number): string | undefined {
  if (process.platform !== 'linux') return undefined
  try {
    const raw = readFileSync(`/proc/${pid}/stat`, 'utf8')
    const rparen = raw.lastIndexOf(')')
    if (rparen === -1) return undefined
    const fields = raw.slice(rparen + 2).trim().split(/\s+/)
    // Field 22 (1-indexed) is starttime -> index 19 after comm (field 2).
    return fields[19] ? `proc:${fields[19]}` : undefined
  } catch {
    return undefined
  }
}

export function defaultGetProcessStart(pid: number, readPs = defaultReadPs): string | undefined {
  const procStart = readProcStartTime(pid)
  if (procStart) return procStart
  const lstart = readPs(pid, 'lstart=')
  return lstart || undefined
}

function isMainCursorAgentCmd(cmd: string): boolean {
  // Exclude helper binaries that live inside cursor-agent/versions/<ver>/ (e.g. cursorsandbox).
  if (/\b(?:cursorsandbox|cursor-askpass|cursor-agent-worker-sea)\b/.test(cmd)) return false
  if (/cursor-agent\/versions\/[^/\s]+\/index\.js\b/.test(cmd)) return true
  if (/(?:^|\/|\s)cursor-agent-sea(?:\s|$)/.test(cmd)) return true
  if (/(?:^|\/|\s)cursor-agent(?:\s|$)/.test(cmd)) return true
  if (/(?:^|\/)agent(?:\s|$)/.test(cmd) && /(?:--workspace|--disable-sigusr1|cursor-agent)/.test(cmd)) return true
  return false
}

export function detectOwner(
  env: NodeJS.ProcessEnv = process.env,
  startPid: number = process.ppid,
  readPs: (pid: number, format: string) => string | undefined = defaultReadPs,
): string | undefined {
  const override = env.REX_DOORBELL_OWNER?.trim()
  if (override) {
    if (!ownerPattern.test(override)) throw new Error(`Invalid REX_DOORBELL_OWNER: ${override}`)
    return override
  }
  const convId = env.CURSOR_CONVERSATION_ID?.trim()
  if (convId && ownerPattern.test(`cursor-conv:${convId}`)) return `cursor-conv:${convId}`

  let cur = startPid
  for (let hop = 0; hop < 16 && Number.isInteger(cur) && cur > 1; hop++) {
    const line = readPs(cur, 'ppid=,command=')
    if (!line) break
    const match = line.match(/^(\d+)\s+(.*)$/)
    if (!match) break
    const parent = Number(match[1])
    const cmd = match[2]
    if (isMainCursorAgentCmd(cmd)) return `cursor-pid:${cur}`
    if (parent === cur) break
    cur = parent
  }

  const rexBlock = env.REX_BLOCK?.trim()
  if (rexBlock && blockRe.test(rexBlock)) return `rex-${rexBlock}`
  return undefined
}

function usage(): string {
  return [
    'Usage:',
    '  rex-doorbell-watch arm <session:UUID> <block:UUID> [timeoutSeconds | --timeout <1..604800>]',
    '  rex-doorbell-watch list [--all]',
    '  rex-doorbell-watch cancel <session:UUID> <block:UUID> [--takeover]',
  ].join('\n')
}

export function parseArmArgs(args: string[]): {session: string, block: string, timeoutSeconds?: number} | {error: string} {
  const positional: string[] = []
  let timeoutRaw: string | undefined
  for (let i = 0; i < args.length; i++) {
    const arg = args[i]
    if (arg === '--timeout' || arg === '-t') {
      if (i + 1 >= args.length) return {error: 'Missing value for --timeout'}
      timeoutRaw = args[++i]
    } else if (arg.startsWith('--timeout=')) {
      timeoutRaw = arg.slice('--timeout='.length)
    } else if (arg.startsWith('-')) {
      return {error: `Unknown flag: ${arg}`}
    } else {
      positional.push(arg)
    }
  }
  if (positional.length < 2 || positional.length > 3) return {error: usage()}
  if (positional.length === 3) {
    if (timeoutRaw !== undefined) return {error: 'Specify timeout either positionally or with --timeout, not both'}
    timeoutRaw = positional[2]
  }
  const [session, block] = positional
  if (!sessionRe.test(session) || !blockRe.test(block)) return {error: 'Invalid registration ID'}
  if (timeoutRaw === undefined) return {session, block}
  const seconds = Number(timeoutRaw)
  if (!Number.isInteger(seconds) || seconds < 1 || seconds > 604800) {
    return {error: 'timeoutSeconds must be 1..604800'}
  }
  return {session, block, timeoutSeconds: seconds}
}

function matchesWatcherArgs(tokens: string[], session: string, block: string): boolean {
  for (let i = 0; i < tokens.length; i++) {
    const t = tokens[i]
    const isEntry = t === 'rex-doorbell-watch' || t.endsWith('/rex-doorbell-watch') ||
      t === 'cursor.ts' || t.endsWith('/cursor.ts')
    if (!isEntry) continue
    if (tokens[i + 1] !== 'arm') continue
    // Reuse the exact CLI grammar so any flag placement accepted by `arm` validates here too.
    const parsed = parseArmArgs(tokens.slice(i + 2))
    if (!('error' in parsed) && parsed.session === session && parsed.block === block) return true
  }
  return false
}

export function defaultInspectWatcher(
  record: Pick<StateRecord, 'pid' | 'session' | 'block' | 'processStart'>,
  readPs: (pid: number, format: string) => string | undefined = defaultReadPs,
  getStart: (pid: number) => string | undefined = pid => defaultGetProcessStart(pid, readPs),
): Liveness {
  if (!Number.isInteger(record.pid) || record.pid <= 1) return 'dead'
  try {
    process.kill(record.pid, 0)
  } catch (error: unknown) {
    if ((error as NodeJS.ErrnoException)?.code === 'ESRCH') return 'dead'
    return 'unknown'
  }

  const tokens = readProcCmdlineTokens(record.pid) ?? readPs(record.pid, 'command=')?.split(/\s+/).filter(Boolean)
  if (!tokens || tokens.length === 0) return 'unknown'
  if (!matchesWatcherArgs(tokens, record.session, record.block)) return 'dead'

  if (record.processStart) {
    const actualStart = getStart(record.pid)
    if (!actualStart) return 'unknown'
    if (actualStart !== record.processStart) return 'dead'
  }
  return 'live'
}

export function matchesRexListenerCmd(tokens: string[], session: string, block: string): boolean {
  if (tokens.length < 4) return false
  const bin = tokens[0]
  if (!(bin === 'rex' || bin.endsWith('/rex'))) return false
  const doIdx = tokens.indexOf('do')
  if (doIdx === -1 || doIdx + 1 >= tokens.length) return false
  const script = tokens[doIdx + 1]
  if (!(script === 'listen.lua' || script.endsWith('/listen.lua'))) return false
  const argsIdx = tokens.indexOf('--args')
  if (argsIdx === -1 || argsIdx + 1 >= tokens.length) return false
  try {
    const payload = JSON.parse(tokens[argsIdx + 1]) as {session?: unknown, block?: unknown}
    return payload.session === session && payload.block === block
  } catch {
    return false
  }
}

export function defaultInspectListener(
  listener: ListenerIdentity,
  session: string,
  block: string,
  readPs: (pid: number, format: string) => string | undefined = defaultReadPs,
  getStart: (pid: number) => string | undefined = pid => defaultGetProcessStart(pid, readPs),
  readTokens: (pid: number) => string[] | undefined = readProcCmdlineTokens,
): Liveness {
  if (!Number.isInteger(listener.pid) || listener.pid <= 1) return 'dead'
  try {
    process.kill(listener.pid, 0)
  } catch (error: unknown) {
    if ((error as NodeJS.ErrnoException)?.code === 'ESRCH') return 'dead'
    return 'unknown'
  }
  const tokens = readTokens(listener.pid) ?? readPs(listener.pid, 'command=')?.split(/\s+/).filter(Boolean)
  if (!tokens || tokens.length === 0) return 'unknown'
  if (!matchesRexListenerCmd(tokens, session, block)) return 'dead'
  // Require captured birth identity before authorizing SIGKILL (PID-reuse safe).
  if (!listener.processStart) return 'unknown'
  const actualStart = getStart(listener.pid)
  if (!actualStart) return 'unknown'
  if (actualStart !== listener.processStart) return 'dead'
  return 'live'
}

export function defaultFindListeners(
  watcherPid: number,
  session: string,
  block: string,
  readPs: (pid: number, format: string) => string | undefined = defaultReadPs,
  getStart: (pid: number) => string | undefined = pid => defaultGetProcessStart(pid, readPs),
): ListenerIdentity[] {
  if (!Number.isInteger(watcherPid) || watcherPid <= 1) return []
  try {
    const out = execFileSync('ps', ['-ww', '-axo', 'pid=,ppid=,command='], {
      encoding: 'utf8',
      timeout: 1000,
      env: cleanPsEnv(),
      stdio: ['ignore', 'pipe', 'ignore'],
    })
    const found: ListenerIdentity[] = []
    for (const line of out.split('\n')) {
      const m = line.trim().match(/^(\d+)\s+(\d+)\s+(.*)$/)
      if (!m) continue
      const pid = Number(m[1])
      const ppid = Number(m[2])
      if (ppid !== watcherPid) continue
      const tokens = readProcCmdlineTokens(pid) ?? m[3].split(/\s+/).filter(Boolean)
      if (!matchesRexListenerCmd(tokens, session, block)) continue
      found.push({pid, processStart: getStart(pid)})
    }
    return found
  } catch {
    return []
  }
}

function paneBase(session: string, block: string): string {
  return `${session.slice('session:'.length)}_${block.slice('block:'.length)}`
}

function statePath(stateDir: string, session: string, block: string): string {
  return resolve(stateDir, `${paneBase(session, block)}.json`)
}

function lockPath(stateDir: string, session: string, block: string): string {
  return resolve(stateDir, `${paneBase(session, block)}.lock`)
}

const validStates = new Set(['starting', 'armed', 'retiring'])

export function readStateFile(path: string, expected?: {session: string, block: string}): StateRead {
  let raw: string
  try {
    raw = readFileSync(path, 'utf8')
  } catch (error: unknown) {
    if ((error as NodeJS.ErrnoException)?.code === 'ENOENT') return {kind: 'missing'}
    return {kind: 'unreadable', error: `Failed to read ${path}: ${String(error)}`}
  }
  try {
    const parsed = JSON.parse(raw) as StateRecord
    const valid =
      typeof parsed === 'object' && parsed !== null && !Array.isArray(parsed) &&
      typeof parsed.token === 'string' && parsed.token.length > 0 &&
      typeof parsed.session === 'string' && sessionRe.test(parsed.session) &&
      typeof parsed.block === 'string' && blockRe.test(parsed.block) &&
      typeof parsed.owner === 'string' && ownerPattern.test(parsed.owner) &&
      Number.isInteger(parsed.pid) && parsed.pid > 1 &&
      typeof parsed.state === 'string' && validStates.has(parsed.state) &&
      Number.isInteger(parsed.timeoutSeconds) && parsed.timeoutSeconds >= 1 && parsed.timeoutSeconds <= 604800 &&
      typeof parsed.deadline === 'string' && typeof parsed.startedAt === 'string' &&
      (parsed.processStart === undefined || (typeof parsed.processStart === 'string' && parsed.processStart.length > 0)) &&
      (parsed.baselineState === undefined || typeof parsed.baselineState === 'string') &&
      (parsed.cancelReason === undefined || (
        typeof parsed.cancelReason === 'object' && parsed.cancelReason !== null &&
        typeof parsed.cancelReason.cancelledBy === 'string' && typeof parsed.cancelReason.takeover === 'boolean'
      ))
    if (!valid) return {kind: 'unreadable', error: `Invalid state record schema in ${path}`}
    if (expected && (parsed.session !== expected.session || parsed.block !== expected.block)) {
      return {kind: 'unreadable', error: `State record pane mismatch in ${path}`}
    }
    return {kind: 'ok', record: parsed}
  } catch (error) {
    return {kind: 'unreadable', error: `Malformed JSON in ${path}: ${String(error)}`}
  }
}

function writeRecordAtomic(path: string, record: StateRecord): void {
  const tmp = `${path}.tmp.${process.pid}.${randomUUID()}`
  try {
    writeFileSync(tmp, JSON.stringify(record) + '\n', {mode: 0o600})
    renameSync(tmp, path)
  } catch (error) {
    try { unlinkSync(tmp) } catch { /* ignore */ }
    throw error
  }
}

function isPidDead(pid: number, signalProcess: (pid: number, sig: NodeJS.Signals | 0) => void): boolean {
  if (!Number.isInteger(pid) || pid <= 1) return true
  try {
    signalProcess(pid, 0)
    return false
  } catch (error: unknown) {
    return (error as NodeJS.ErrnoException)?.code === 'ESRCH'
  }
}

type LockOwnerMeta = {pid?: number, token?: string, at?: number}

function readLockOwner(ownerFile: string): LockOwnerMeta | undefined {
  try { return JSON.parse(readFileSync(ownerFile, 'utf8')) as LockOwnerMeta }
  catch { return undefined }
}

export async function withPaneLock<T>(
  stateDir: string,
  session: string,
  block: string,
  selfPid: number,
  signalProcess: (pid: number, sig: NodeJS.Signals | 0) => void,
  sleep: (ms: number) => Promise<void>,
  timeoutMs: number,
  fn: () => Promise<T> | T,
): Promise<T> {
  const dir = lockPath(stateDir, session, block)
  const reclaimDir = `${dir}.reclaim`
  const ownerFile = resolve(dir, 'owner.json')
  const myLockToken = randomUUID()
  const deadline = Date.now() + timeoutMs
  let acquired = false
  for (let attempt = 0; attempt === 0 || Date.now() < deadline; attempt++) {
    try {
      mkdirSync(dir, {mode: 0o700})
      acquired = true
      break
    } catch (error: unknown) {
      if ((error as NodeJS.ErrnoException)?.code !== 'EEXIST') throw error
      let candidateStale = false
      const meta = readLockOwner(ownerFile)
      if (meta) {
        if (typeof meta.pid === 'number' && isPidDead(meta.pid, signalProcess)) candidateStale = true
      } else {
        try {
          if (Date.now() - statSync(dir).mtimeMs > 5000) candidateStale = true
        } catch { /* vanished */ }
      }
      if (candidateStale) {
        // Serialize stale reclamation behind a dedicated `.reclaim` mkdir mutex. Once inside
        // `.reclaim`, re-verify the holder PID is still confirmed dead (ESRCH) before renameSync:
        // a dead holder cannot release `dir`, normal acquirers get EEXIST, and no second reclaimer
        // can enter `.reclaim`, so a live replacement lock can never be clobbered.
        let gotReclaim = false
        try {
          mkdirSync(reclaimDir, {mode: 0o700})
          gotReclaim = true
        } catch (reclaimErr: unknown) {
          if ((reclaimErr as NodeJS.ErrnoException)?.code === 'EEXIST') {
            try {
              if (Date.now() - statSync(reclaimDir).mtimeMs > 15000) {
                try { rmdirSync(reclaimDir) } catch { /* ignore */ }
              }
            } catch { /* vanished */ }
          }
        }
        if (gotReclaim) {
          try {
            const freshMeta = readLockOwner(ownerFile)
            let confirmedStale = false
            if (freshMeta) {
              if (typeof freshMeta.pid === 'number' && isPidDead(freshMeta.pid, signalProcess)) confirmedStale = true
            } else {
              try {
                if (Date.now() - statSync(dir).mtimeMs > 5000) confirmedStale = true
              } catch { /* vanished */ }
            }
            if (confirmedStale) {
              const reclaimed = `${dir}.stale.${selfPid}.${randomUUID()}`
              try {
                renameSync(dir, reclaimed)
                try { rmSync(reclaimed, {recursive: true, force: true}) } catch { /* ignore */ }
                continue
              } catch { /* lock vanished */ }
            }
          } finally {
            try { rmdirSync(reclaimDir) } catch { /* ignore */ }
          }
        }
      }
      await sleep(50)
    }
  }
  if (!acquired) throw new Error(`Timed out acquiring pane lock ${dir} for ${session}/${block}`)
  try {
    writeFileSync(ownerFile, JSON.stringify({pid: selfPid, token: myLockToken, at: Date.now()}) + '\n', {mode: 0o600})
    return await fn()
  } finally {
    const cur = readLockOwner(ownerFile)
    if (cur?.token === myLockToken) {
      try { unlinkSync(ownerFile) } catch { /* ignore */ }
      try { rmdirSync(dir) } catch { /* ignore */ }
    }
  }
}

export async function runCursorCli(argv: string[], deps: CursorDeps = {}): Promise<number> {
  const logFile = deps.logFile ?? resolve(here, '../../../.amp/in/rex-doorbell-cursor.jsonl')
  const stateDir = deps.stateDir ?? resolve(here, '../../../.amp/in/rex-doorbell-cursor')
  const selfPid = deps.pid ?? process.pid
  const stdout = deps.stdout ?? (text => { process.stdout.write(text) })
  const stderr = deps.stderr ?? (text => { process.stderr.write(text) })
  const readPs = deps.readPs ?? defaultReadPs
  const getProcessStart = deps.getProcessStart ?? (pid => defaultGetProcessStart(pid, readPs))
  const inspectWatcher = deps.inspectWatcher ?? (rec => defaultInspectWatcher(rec, readPs, getProcessStart))
  const findListeners = deps.findListeners ?? ((wpid, sess, blk) => defaultFindListeners(wpid, sess, blk, readPs, getProcessStart))
  const inspectListener = deps.inspectListener ?? ((listener, sess, blk) => defaultInspectListener(listener, sess, blk, readPs, getProcessStart))
  const signalProcess = deps.signalProcess ?? ((pid, sig) => { process.kill(pid, sig) })
  const sleep = deps.sleep ?? defaultSleep
  const lockTimeoutMs = deps.lockTimeoutMs ?? 2000
  const startupWaitMs = deps.startupWaitMs ?? 10500
  const retireWaitMs = deps.retireWaitMs ?? 2500
  const registerSignals = deps.registerSignals ?? (handler => {
    const sigs: NodeJS.Signals[] = ['SIGTERM', 'SIGINT', 'SIGHUP']
    const listeners = sigs.map(sig => {
      const fn = () => handler(sig)
      process.on(sig, fn)
      return [sig, fn] as const
    })
    return () => { for (const [sig, fn] of listeners) process.off(sig, fn) }
  })

  const [cmd, ...rest] = argv
  if (!cmd || cmd === '-h' || cmd === '--help') {
    stdout(usage() + '\n')
    return cmd ? 0 : 2
  }

  let owner: string | undefined
  try {
    owner = deps.owner ?? detectOwner(deps.env ?? process.env, deps.ppid ?? process.ppid, readPs)
  } catch (error) {
    stderr(`${error instanceof Error ? error.message : String(error)}\n`)
    return 2
  }
  const requireOwner = (): string | undefined => {
    if (owner) return owner
    stderr('Cannot determine a stable host owner (no Cursor Agent ancestor, CURSOR_CONVERSATION_ID, or REX_BLOCK found). Run inside Cursor Agent or set REX_DOORBELL_OWNER.\n')
    return undefined
  }

  try { mkdirSync(stateDir, {recursive: true, mode: 0o700}) }
  catch (error) { stderr(`rex-doorbell state directory unavailable: ${String(error)}\n`); return 1 }

  const lock = <T>(session: string, block: string, fn: () => Promise<T> | T) =>
    withPaneLock(stateDir, session, block, selfPid, signalProcess, sleep, lockTimeoutMs, fn)

  if (cmd === 'list') {
    let all = false
    for (const arg of rest) {
      if (arg === '--all') all = true
      else { stderr(`Unknown flag: ${arg}\n${usage()}\n`); return 2 }
    }
    const activeOwner = all ? owner : requireOwner()
    if (!all && !activeOwner) return 1
    const records: (StateRecord & {liveness?: Liveness})[] = []
    for (const name of readdirSync(stateDir).sort()) {
      if (!name.endsWith('.json') || name.includes('.tmp.')) continue
      const full = resolve(stateDir, name)
      const state = readStateFile(full)
      // Never delete unreadable/transient files from list.
      if (state.kind !== 'ok') continue
      const rec = state.record
      const status = inspectWatcher(rec)
      if (status === 'dead') {
        try {
          await lock(rec.session, rec.block, () => {
            const cur = readStateFile(full)
            if (cur.kind === 'ok' && cur.record.token === rec.token && inspectWatcher(cur.record) === 'dead') {
              try { unlinkSync(full) } catch { /* ignore */ }
            }
          })
        } catch { /* contended; leave for next operation */ }
        continue
      }
      if (all || rec.owner === activeOwner) {
        records.push(status === 'unknown' ? {...rec, liveness: 'unknown'} : rec)
      }
    }
    stdout(JSON.stringify(records) + '\n')
    return 0
  }

  if (cmd === 'cancel') {
    let takeover = false
    const positional: string[] = []
    for (const arg of rest) {
      if (arg === '--takeover') takeover = true
      else if (arg.startsWith('-')) { stderr(`Unknown flag: ${arg}\n${usage()}\n`); return 2 }
      else positional.push(arg)
    }
    if (positional.length !== 2) { stderr(usage() + '\n'); return 2 }
    const [session, block] = positional
    if (!sessionRe.test(session) || !blockRe.test(block)) { stderr('Invalid registration ID\n'); return 2 }
    const activeOwner = requireOwner()
    if (!activeOwner) return 1

    const full = statePath(stateDir, session, block)
    let prep:
      | {kind: 'absent'}
      | {kind: 'error', message: string}
      | {kind: 'cancel', rec: StateRecord, listeners: ListenerIdentity[]}
    try {
      prep = await lock(session, block, () => {
        const state = readStateFile(full, {session, block})
        if (state.kind === 'missing') return {kind: 'absent' as const}
        if (state.kind === 'unreadable') {
          return {kind: 'error' as const, message: `Unreadable state file for ${session}/${block} (${state.error}); inspect processes and state file before cancelling`}
        }
        const rec = state.record
        const status = inspectWatcher(rec)
        if (status === 'dead') {
          try { unlinkSync(full) } catch { /* ignore */ }
          return {kind: 'absent' as const}
        }
        if (status === 'unknown') {
          return {kind: 'error' as const, message: `Cannot verify watcher PID ${rec.pid} for ${session}/${block}; inspect processes before cancelling`}
        }
        if (rec.owner !== activeOwner && !takeover) {
          return {kind: 'error' as const, message: `Registration owned by ${rec.owner}; ask Peter before changing another sitting's coverage (or pass --takeover when authorized)`}
        }
        const isTakeover = takeover && rec.owner !== activeOwner
        // Mark retiring immediately so concurrent duplicate arms wait instead of reusing a dying watcher.
        const updated: StateRecord = {
          ...rec,
          state: 'retiring',
          cancelReason: {cancelledBy: activeOwner, takeover: isTakeover},
        }
        writeRecordAtomic(full, updated)
        return {kind: 'cancel' as const, rec: updated, listeners: findListeners(rec.pid, session, block)}
      })
    } catch (error) {
      stderr(`${error instanceof Error ? error.message : String(error)}\n`)
      return 1
    }

    if (prep.kind === 'absent') {
      stdout(JSON.stringify({state: 'absent'}) + '\n')
      return 0
    }
    if (prep.kind === 'error') {
      stderr(`${prep.message}\n`)
      return 1
    }

    const {rec} = prep
    const listenerMap = new Map<number, ListenerIdentity>()
    for (const l of prep.listeners) listenerMap.set(l.pid, l)
    const probeAlive = (pid: number) => !isPidDead(pid, signalProcess)
    try { signalProcess(rec.pid, 'SIGTERM') } catch { /* already exited */ }

    // Exceed core.ts's 1000ms listener-stop budget before escalating to SIGKILL.
    let gone = !probeAlive(rec.pid)
    for (let i = 0; i < 32 && !gone; i++) {
      await sleep(50)
      gone = !probeAlive(rec.pid)
    }

    if (!gone && inspectWatcher(rec) === 'live') {
      for (const l of findListeners(rec.pid, session, block)) {
        if (!listenerMap.has(l.pid)) listenerMap.set(l.pid, l)
      }
      try { signalProcess(rec.pid, 'SIGKILL') } catch { /* already exited */ }
      for (const l of listenerMap.values()) {
        if (inspectListener(l, session, block) === 'live') {
          try { signalProcess(l.pid, 'SIGKILL') } catch { /* already exited */ }
        }
      }
      for (let i = 0; i < 20 && !gone; i++) {
        await sleep(50)
        gone = !probeAlive(rec.pid)
      }
    }

    // Re-validate snapshotted listeners (with birth identity) before any SIGKILL; treat unknown as uncertain.
    const uncertainListeners: number[] = []
    for (const l of listenerMap.values()) {
      const st = inspectListener(l, session, block)
      if (st === 'live') {
        try { signalProcess(l.pid, 'SIGKILL') } catch { /* ignore */ }
        await sleep(50)
        if (inspectListener(l, session, block) !== 'dead') uncertainListeners.push(l.pid)
      } else if (st === 'unknown') {
        uncertainListeners.push(l.pid)
      }
    }
    const watcherStatus = gone ? 'dead' : inspectWatcher(rec)
    if (watcherStatus !== 'dead' || uncertainListeners.length > 0) {
      stderr(`Cleanup uncertain for ${session}/${block}: watcher PID ${rec.pid} (${watcherStatus}) listeners=[${uncertainListeners.join(',')}]; inspect processes before re-arming\n`)
      return 1
    }

    try {
      await lock(session, block, () => {
        const cur = readStateFile(full)
        if (cur.kind === 'ok' && cur.record.token === rec.token) {
          try { unlinkSync(full) } catch { /* ignore */ }
        }
      })
    } catch { /* best effort */ }

    stdout(JSON.stringify({
      state: 'cancelled',
      session,
      block,
      owner: rec.owner,
      watcherPid: rec.pid,
      note: 'Call cursor::AwaitShell(shell_id, block_until_ms: 0) to suppress any stale wake notification.',
    }) + '\n')
    return 0
  }

  if (cmd !== 'arm') {
    stderr(`Unknown command: ${cmd}\n${usage()}\n`)
    return 2
  }

  const parsed = parseArmArgs(rest)
  if ('error' in parsed) {
    stderr(parsed.error + '\n')
    return 2
  }
  const activeOwner = requireOwner()
  if (!activeOwner) return 1

  const {session, block, timeoutSeconds} = parsed
  const seconds = timeoutSeconds ?? 86400
  const full = statePath(stateDir, session, block)
  const myToken = randomUUID()
  const myStart = getProcessStart(selfPid)
  const initialRecord: StateRecord = {
    token: myToken,
    session,
    block,
    owner: activeOwner,
    pid: selfPid,
    ...(myStart ? {processStart: myStart} : {}),
    state: 'starting',
    timeoutSeconds: seconds,
    deadline: new Date(Date.now() + seconds * 1000).toISOString(),
    startedAt: new Date().toISOString(),
  }

  type ReserveOutcome =
    | {kind: 'reserved'}
    | {kind: 'reused', record: StateRecord}
    | {kind: 'wait', phase: 'starting' | 'retiring', token: string}
    | {kind: 'error', message: string}

  let waitPhase: 'starting' | 'retiring' | undefined
  let waitToken: string | undefined
  let phaseDeadline = 0
  let phaseRounds = 0
  let reserved = false
  for (let round = 0; round < 300; round++) {
    let outcome: ReserveOutcome
    try {
      outcome = await lock(session, block, () => {
        const state = readStateFile(full, {session, block})
        if (state.kind === 'missing') {
          writeRecordAtomic(full, initialRecord)
          return {kind: 'reserved' as const}
        }
        if (state.kind === 'unreadable') {
          return {kind: 'error' as const, message: `Unreadable state file for ${session}/${block} (${state.error}); inspect processes and state file before arming`}
        }
        const existing = state.record
        const status = inspectWatcher(existing)
        if (status === 'dead') {
          writeRecordAtomic(full, initialRecord)
          return {kind: 'reserved' as const}
        }
        if (status === 'unknown') {
          return {kind: 'error' as const, message: `Cannot verify liveness of existing watcher PID ${existing.pid} for ${session}/${block}; inspect processes before re-arming`}
        }
        if (existing.owner !== activeOwner) {
          return {kind: 'error' as const, message: `Registration owned by ${existing.owner}; cancel or stop that watcher before arming in this host`}
        }
        if (existing.state === 'retiring') {
          return {kind: 'wait' as const, phase: 'retiring' as const, token: existing.token}
        }
        if (timeoutSeconds !== undefined && existing.timeoutSeconds !== seconds) {
          return {kind: 'error' as const, message: 'Live registration has a different timeout; cancel before changing it'}
        }
        if (existing.state === 'starting') {
          return {kind: 'wait' as const, phase: 'starting' as const, token: existing.token}
        }
        return {kind: 'reused' as const, record: existing}
      })
    } catch (error) {
      stderr(`${error instanceof Error ? error.message : String(error)}\n`)
      return 1
    }

    if (outcome.kind === 'reserved') { reserved = true; break }
    if (outcome.kind === 'error') { stderr(`${outcome.message}\n`); return 1 }
    if (outcome.kind === 'reused') {
      stdout(JSON.stringify({...outcome.record, reused: true, alreadyArmed: true}) + '\n')
      return 0
    }
    const phaseLimit = outcome.phase === 'starting' ? startupWaitMs : retireWaitMs
    if (waitPhase !== outcome.phase || waitToken !== outcome.token) {
      waitPhase = outcome.phase
      waitToken = outcome.token
      phaseDeadline = Date.now() + phaseLimit
      phaseRounds = 0
    }
    phaseRounds += 1
    if (Date.now() > phaseDeadline || phaseRounds > Math.max(1, Math.ceil(phaseLimit / 50))) {
      stderr(`Timed out waiting for existing ${outcome.phase} registration on ${session}/${block}\n`)
      return 1
    }
    await sleep(50)
  }
  if (!reserved) {
    stderr(`Could not reserve registration for ${session}/${block}\n`)
    return 1
  }

  let resolveDone!: (code: number) => void
  const done = new Promise<number>(resolveExit => { resolveDone = resolveExit })
  let shuttingDown = false
  let delivered = false
  const armAbort = new AbortController()

  const markRetiring = async (): Promise<CancelReason | undefined> => {
    try {
      return await lock(session, block, () => {
        const cur = readStateFile(full)
        if (cur.kind !== 'ok' || cur.record.token !== myToken) return undefined
        writeRecordAtomic(full, {...cur.record, state: 'retiring'})
        return cur.record.cancelReason
      })
    } catch {
      const cur = readStateFile(full)
      return cur.kind === 'ok' && cur.record.token === myToken ? cur.record.cancelReason : undefined
    }
  }

  const release = async () => {
    try {
      await lock(session, block, () => {
        const cur = readStateFile(full)
        if (cur.kind === 'ok' && cur.record.token === myToken) {
          try { unlinkSync(full) } catch { /* ignore */ }
        }
      })
    } catch {
      const cur = readStateFile(full)
      if (cur.kind === 'ok' && cur.record.token === myToken) {
        try { unlinkSync(full) } catch { /* ignore */ }
      }
    }
  }

  const doorbell = createDoorbell({
    logFile,
    hostLog: message => stderr(`${message}\n`),
    deliver: async (target, content, kind, data) => {
      if (target !== activeOwner) throw new Error(`Cursor delivers only to its own owner ${activeOwner}, not ${target}`)
      if (kind === 'dispose-append') { stderr(`${content}\n`); return }
      delivered = true
      await release()
      stdout(`${content}\n`)
      stdout(JSON.stringify({
        state: 'attention',
        reason: data.reason,
        session: data.session,
        block: data.block,
        ...(data.exitCode === undefined ? {} : {exitCode: data.exitCode}),
      }) + '\n')
      // Resolve before exiting so core.ts records append-receipt in rex-doorbell-cursor.jsonl.
      setImmediate(() => resolveDone(0))
    },
    validTarget: target => target === activeOwner && ownerPattern.test(target),
  })

  const unregisterSignals = registerSignals(sig => {
    if (shuttingDown || delivered) return
    shuttingDown = true
    const exitCode = sig === 'SIGINT' ? 130 : sig === 'SIGHUP' ? 129 : 143
    armAbort.abort()
    void (async () => {
      const reason = await markRetiring()
      try {
        await doorbell.cancel({session, block}, {id: activeOwner, signal: new AbortController().signal})
      } catch { /* logged by core */ }
      await release()
      const selfCancelled = Boolean(reason && reason.cancelledBy === activeOwner && !reason.takeover)
      if (reason?.takeover) {
        stdout(`Rex doorbell: ${session}/${block} registration cancelled by ${reason.cancelledBy} (takeover); inspect the handoff under Peter's existing authority.\n`)
        stdout(JSON.stringify({
          state: 'cancelled', selfCancelled: false, takeover: true, cancelledBy: reason.cancelledBy,
          session, block, watcherPid: selfPid,
        }) + '\n')
      } else if (selfCancelled) {
        stdout(JSON.stringify({state: 'cancelled', selfCancelled: true, session, block, watcherPid: selfPid}) + '\n')
      } else {
        stdout(`Rex doorbell: coverage_lost (watcher terminated by ${sig}). Registered pane ${block} in ${session}. Its listener has stopped. Inspect the worker's current state and results; explicitly re-arm if work remains. This notification grants no approvals.\n`)
        stdout(JSON.stringify({state: 'cancelled', selfCancelled: false, signal: sig, session, block, watcherPid: selfPid}) + '\n')
      }
      resolveDone(exitCode)
    })()
  })

  try {
    const raw = await doorbell.arm(
      {session, block, ...(timeoutSeconds === undefined ? {} : {timeoutSeconds})},
      {id: activeOwner, signal: armAbort.signal},
    )
    const result = JSON.parse(raw) as Record<string, unknown>
    if (shuttingDown) return await done
    if (result.state !== 'armed') {
      await release()
      stdout(JSON.stringify({...result, watcherPid: selfPid}) + '\n')
      return result.state === 'existing' ? 0 : 1
    }
    let retiringDuringStartup = false
    await lock(session, block, () => {
      const cur = readStateFile(full, {session, block})
      if (cur.kind !== 'ok' || cur.record.token !== myToken) throw new Error('Registration ownership lost during startup')
      // Never revert `retiring` back to `armed`, and preserve any cancelReason written concurrently.
      if (shuttingDown || cur.record.state === 'retiring') {
        retiringDuringStartup = true
        return
      }
      const armedRecord: StateRecord = {
        ...cur.record,
        state: 'armed',
        timeoutSeconds: Number(result.timeoutSeconds ?? seconds),
        deadline: String(result.deadline ?? initialRecord.deadline),
        ...(typeof result.baselineState === 'string' ? {baselineState: result.baselineState} : {}),
      }
      writeRecordAtomic(full, armedRecord)
    })
    if (shuttingDown || retiringDuringStartup) return await done
    stdout(JSON.stringify({...result, watcherPid: selfPid}) + '\n')
    // Stay alive as Cursor's managed background shell until attention or signal.
    return await done
  } catch (error) {
    if (shuttingDown) return await done
    // Post-spawn error (e.g. ENOSPC writing armed state): mark retiring and cancel listener before releasing.
    await markRetiring()
    let cleaned = false
    try {
      await doorbell.cancel({session, block}, {id: activeOwner, signal: new AbortController().signal})
      cleaned = true
    } catch { /* logged by core */ }
    if (cleaned) await release()
    stderr(`${error instanceof Error ? error.message : String(error)}${cleaned ? '' : ' (listener cleanup uncertain; inspect processes)'}\n`)
    return 1
  } finally {
    unregisterSignals()
  }
}

const isMain = () => {
  if (!process.argv[1]) return false
  try { return realpathSync(process.argv[1]) === realpathSync(fileURLToPath(import.meta.url)) }
  catch { return false }
}

if (isMain()) {
  runCursorCli(process.argv.slice(2)).then(code => { process.exit(code) })
}
