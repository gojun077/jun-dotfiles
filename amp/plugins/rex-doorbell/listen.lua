-- Bounded pane-attention listener. No prompt sending, polling, or turn inference.
local a = rex.args
assert(type(a.session) == "string" and a.session:match("^session:"), "session ID required")
assert(type(a.block) == "string" and a.block:match("^block:"), "block ID required")
assert(type(a.seconds) == "number" and a.seconds >= 1 and a.seconds <= 604800, "1..604800 seconds required")
local terminal = "com.superlogical.terminal"
local finished, working = false, false
local baseline_state, baseline_time

local function emit(kind, reason, exit_code, reported_at)
  print(assert(rex.json.encode({kind=kind, reason=reason, exit_code=exit_code, reported_at=reported_at,
    baseline_state=baseline_state, baseline_updated_at=baseline_time,
    session=a.session, block=a.block})))
  io.stdout:flush()
end

local function finish(kind, reason, exit_code, reported_at)
  if finished then return end
  finished = true
  emit(kind, reason, exit_code, reported_at)
  rex.stop(0)
end

local function timestamp(value)
  if not value then return end
  local y, m, d, h, minute, s, suffix = value:match("^(%d%d%d%d)%-(%d%d)%-(%d%d)T(%d%d):(%d%d):(%d%d)(.*)$")
  if not y then return end
  y, m = tonumber(y), tonumber(m)
  local fraction = suffix:match("^%.(%d+)") or ""
  local zone = suffix:gsub("^%.%d+", "")
  local offset = 0
  if zone ~= "Z" then
    local sign, hours, minutes = zone:match("^([+-])(%d%d):(%d%d)$")
    if not sign then return end
    offset = (tonumber(hours) * 60 + tonumber(minutes)) * 60 * (sign == "-" and -1 or 1)
  end
  local months = {0,31,59,90,120,151,181,212,243,273,304,334}
  local previous = y - 1
  local days = 365 * previous + math.floor(previous/4) - math.floor(previous/100) + math.floor(previous/400)
  days = days + months[m] + tonumber(d) - 1
  if m > 2 and y % 4 == 0 and (y % 100 ~= 0 or y % 400 == 0) then days = days + 1 end
  -- Keep nanoseconds separate: a floating point epoch loses sub-microsecond precision.
  return days * 86400 + tonumber(h) * 3600 + tonumber(minute) * 60 + tonumber(s) - offset,
    (fraction .. "000000000"):sub(1, 9)
end

local function status(state, reported_at)
  local base, base_fraction = timestamp(baseline_time)
  local current, fraction = timestamp(reported_at)
  if base and current and (current < base or (current == base and fraction <= base_fraction)) then
    -- The snapshot's own working report, replayed after a queued root removal, restores working.
    -- Equal-timestamp terminal reports stay suppressed: the baseline already returned them.
    if state == "working" and current == base and fraction == base_fraction then working = true end
    return
  end
  if state == "working" then working = true
  elseif state == "done" or state == "error" or state == "blocked" then
    finish("attention", state, nil, reported_at)
  elseif state == "idle" and working then finish("attention", "idle_after_working", nil, reported_at) end
end

-- Register before attaching/snapshotting. Rex queues events during top-level RPCs.
rex.on("block_event", function(ctx, ev)
  if ctx.session_id ~= a.session or ctx.block_id ~= a.block or ev.creator_name ~= terminal then return end
  if ev.name == "child_exited" then
    finish("attention", "child_exited", ev.exit_code)
  elseif ev.name == "program_status_changed" and (ev.id == nil or ev.id == "") then
    status((ev.record or {}).state, (ev.record or {}).updated_at)
  elseif ev.name == "program_status_removed" then
    for _, id in ipairs(ev.ids or {}) do if id == "" then working = false end end
  end
end)
rex.on("block_closed", function(ctx, ev)
  if (ctx.session_id or ev.session_id) == a.session and (ctx.block_id or ev.block_id) == a.block then
    finish("attention", "block_closed")
  end
end)
rex.on("session_destroyed", function(ctx, ev)
  if (ctx.session_id or ev.session_id) == a.session then finish("attention", "session_destroyed") end
end)

local attached, attach_error = rex.session.attach{session_id=a.session}
assert(attached and attached.client_id, attach_error or "attach failed")
local function call(method)
  local result, err = rex.call(terminal .. "." .. method,
    {session_id=a.session, block_id=a.block, args={}})
  assert(result, err)
  return result
end
local snapshot = call("program_status")
assert(type(snapshot.records) == "table", "missing status records")
local process = call("process")
-- While running, API 12 omits last_exit and API 14 sends null (nil here); a missing child is also not proof of exit.
if process.last_exit then finish("existing", "child_exited", process.last_exit.exit_code) end
for _, record in ipairs(snapshot.records) do
  if record.id == nil or record.id == "" then
    baseline_state, baseline_time = record.state, record.updated_at
    working = record.state == "working"
  end
end
rex.after(a.seconds, function() finish("attention", "timeout") end)
emit("armed", "subscribed")
