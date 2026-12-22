// Smoke test, not a behavior test: loads the rex-doorbell Pi adapter with Pi's own discovery and loader, through a symlink in a
// throwaway agent directory, as ~/.pi/agent/extensions/ does. No Pi session, model call or Rex
// process: the factory only registers tools and handlers. Run with Node, as Pi itself runs:
//   node amp/plugins/tests/rex-doorbell-pi-load.mjs
// Set PI_PACKAGE to the @earendil-works/pi-coding-agent directory to override discovery.
import { execFileSync } from 'node:child_process'
import { existsSync, mkdirSync, mkdtempSync, realpathSync, rmSync, symlinkSync } from 'node:fs'
import { tmpdir } from 'node:os'
import { dirname, join, resolve } from 'node:path'
import { fileURLToPath, pathToFileURL } from 'node:url'

const here = dirname(fileURLToPath(import.meta.url))
const source = resolve(here, '../rex-doorbell/pi.ts')
let pkg = process.env.PI_PACKAGE
if (!pkg) {
  let bin
  try { bin = execFileSync('/bin/sh', ['-c', 'command -v pi'], {encoding: 'utf8'}).trim() } catch {}
  if (!bin) { console.log('SKIP: pi not on PATH (set PI_PACKAGE)'); process.exit(0) }
  pkg = resolve(dirname(realpathSync(bin)), '../..') // .../pi-coding-agent/dist/bundle/cli.js
}
// The pi command runs the bundled build (dist/bundle), whose loader differs from dist/index.js.
const entry = ['dist/bundle/index.js', 'dist/index.js'].map(file => join(pkg, file)).find(file => existsSync(file))
const { discoverAndLoadExtensions } = await import(pathToFileURL(entry).href)

const failures = []
const check = (ok, message) => { if (!ok) failures.push(message) }
const root = realpathSync(mkdtempSync(join(tmpdir(), 'doorbell-pi-load-')))
try {
  const agentDir = join(root, 'agent'), cwd = join(root, 'project')
  mkdirSync(join(agentDir, 'extensions'), {recursive: true}); mkdirSync(cwd)
  const link = join(agentDir, 'extensions/rex-doorbell.ts')
  symlinkSync(source, link)
  const result = await discoverAndLoadExtensions([], cwd, agentDir)
  check(result.errors.length === 0, `load errors: ${JSON.stringify(result.errors)}`)
  const ext = result.extensions.find(e => e.path === link || e.resolvedPath === link || e.resolvedPath === realpathSync(source))
  check(ext, `extension not discovered; found ${JSON.stringify(result.extensions.map(e => e.path))}`)
  if (ext) {
    const tools = [...ext.tools.keys()].sort()
    check(JSON.stringify(tools) === JSON.stringify(['rex_doorbell_arm', 'rex_doorbell_cancel', 'rex_doorbell_list']), `tools: ${tools}`)
    const schema = name => { const tool = ext.tools.get(name); return tool?.definition?.parameters ?? tool?.parameters }
    const id = '[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}'
    const pane = {session: {type: 'string', pattern: `^session:${id}$`}, block: {type: 'string', pattern: `^block:${id}$`}}
    const expected = {
      rex_doorbell_arm: {type: 'object', properties: {...pane, timeoutSeconds: {type: 'integer', minimum: 1, maximum: 604800}}, required: ['session', 'block'], additionalProperties: false},
      rex_doorbell_cancel: {type: 'object', properties: pane, required: ['session', 'block'], additionalProperties: false},
      rex_doorbell_list: {type: 'object', properties: {}, additionalProperties: false},
    }
    for (const [name, want] of Object.entries(expected)) {
      check(JSON.stringify(schema(name)) === JSON.stringify(want), `${name} schema: ${JSON.stringify(schema(name))}`)
    }
    for (const event of ['session_start', 'session_shutdown', 'agent_start', 'agent_settled', 'session_compact', 'session_compact_failed', 'session_tree']) {
      check((ext.handlers.get(event) ?? []).length > 0, `no ${event} handler`)
    }
  }
} finally { rmSync(root, {recursive: true, force: true}) }
if (failures.length) { console.error(`FAIL rex-doorbell Pi load:\n- ${failures.join('\n- ')}`); process.exit(1) }
console.log(`PASS rex-doorbell Pi load: Pi's loader followed the symlink and registered 3 tools with their schemas and 7 lifecycle handlers (${entry})`)
