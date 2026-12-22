// Amp adapter for rex-doorbell. The shared logic lives in core.ts; the Pi adapter is pi.ts.
import type { PluginAPI } from '@ampcode/plugin'
import { resolve } from 'node:path'
import { createDoorbell, here, id, paneProperties, type Input } from './core.ts'

export const description = 'Native Rex pane attention: explicitly arm, list, or cancel independent one-shot registrations. Best effort; no approvals, polling, retry, or reconnect.'

const properties = {
  ...paneProperties,
  takeover: {type: 'boolean', description: "Explicitly take responsibility for another sitting's registration. Requires authority over that sitting's workers."},
} as const

export default function (amp: PluginAPI) {
  const doorbell = createDoorbell({
    logFile: resolve(here, '../../../.amp/in/rex-doorbell.jsonl'),
    hostLog: message => amp.logger.log(message),
    deliver: async (target, content) => { await amp.threads.get(target).appendUserMessage({type: 'user-message', content}) },
    validTarget: target => new RegExp(`^T-${id}$`).test(target),
  })
  amp.onDispose(() => doorbell.dispose())
  for (const event of ['agent.start', 'agent.end'] as const) {
    amp.on(event, (_event, ctx) => {
      if (doorbell.watches(ctx.thread.id)) doorbell.log(event, {target: ctx.thread.id})
    })
  }
  amp.registerTool({
    name: 'rex_doorbell_list',
    description: 'List all live Rex registrations in this plugin host, including owner and target, for handover. Terminal outcomes are evicted and logged. This is not a worker-completion check.',
    inputSchema: {type: 'object', properties: {}, additionalProperties: false},
    async execute() { return doorbell.list() },
  })
  amp.registerTool({
    name: 'rex_doorbell_cancel',
    description: 'Cancel one registration, freeing the pane for explicit re-arm. Stops only the listener. Authorized takeover cancellation attempts a warning to the previous target. An append already dispatched cannot be retracted.',
    inputSchema: {type: 'object', properties, required: ['session', 'block'], additionalProperties: false},
    async execute(raw, ctx) { return doorbell.cancel(raw as Input, {id: ctx.thread.id, signal: ctx.signal}) },
  })
  amp.registerTool({
    name: 'rex_doorbell_arm',
    description: 'Arm before dispatch or follow-up, or after a notice if work remains. Defaults to this thread and 24 hours. Inspect terminal baselineState before waiting. Wait for armed before sending; reused:true means the existing listener watches the next attention event, not a particular turn. Retiring listeners stop before a fresh arm. Authorized takeover retargets live coverage and warns the previous target. No retry/reconnect or turn inference. Only override targetThreadID when authorized.',
    inputSchema: {type: 'object', properties: {...properties,
      targetThreadID: {type: 'string', pattern: `^T-${id}$`},
      timeoutSeconds: {type: 'integer', minimum: 1, maximum: 604800},
    }, required: ['session', 'block'], additionalProperties: false},
    async execute(raw, ctx) {
      // ctx.thread is read per call: a successor sitting may run in the same host.
      return doorbell.arm(raw as Input, {id: ctx.thread.id, signal: ctx.signal})
    },
  })
}
