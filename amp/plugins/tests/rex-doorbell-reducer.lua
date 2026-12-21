-- Offline tests: execute the real listener against a fake Rex API, never a server.
local source = arg[0]:gsub("tests/rex%-doorbell%-reducer.lua$", "rex-doorbell/listen.lua")
local count = 0
local function run(records, process, events, expected, attach_ok, kind)
  local handlers, timers, output = {}, {}, {}
  local stopped = {}
  local env = setmetatable({print=function() end}, {__index=_G})
  env.rex = {
    args={session="session:test", block="block:test", seconds=1},
    on=function(name, fn) handlers[name] = fn end,
    after=function(_, fn) timers[#timers+1] = fn end,
    stop=function() error(stopped) end,
    json={encode=function(value) output[#output+1]=value; return "{}" end},
    session={attach=function() if attach_ok == false then return nil,"no attach" end; return {client_id="client:test"} end},
    call=function(method)
      if method:match("program_status$") then return {records=records} end
      return process
    end,
  }
  local ok, err = pcall(assert(loadfile(source, "t", env)))
  if attach_ok == false then assert(not ok and tostring(err):match("no attach"), tostring(err))
  else assert(ok or err == stopped, tostring(err)) end
  if ok then
    for _, event in ipairs(events) do
      local fn = event.type == "timer" and timers[1] or handlers[event.type or "block_event"]
      local ev = event.ev or {creator_name="com.superlogical.terminal", name="program_status_changed", record={state=event.state, updated_at=event.time}, id=event.id}
      local accepted, error_value = pcall(fn, event.ctx or {session_id="session:test", block_id="block:test"}, ev)
      assert(accepted or error_value == stopped, tostring(error_value))
      if not accepted then break end
    end
  end
  local last = output[#output]
  assert((last and last.reason or "none") == expected, (last and last.reason or "none") .. " != " .. expected)
  if last then
    assert(last.kind == (kind or (expected == "subscribed" and "armed" or "attention")), last.kind)
    if last.kind == "attention" then assert(output[1].kind == "armed" and #output == 2) end
  end
  assert(#output <= 2, "more than one terminal outcome")
  count = count + 1
end
for _, state in ipairs({"done", "error", "blocked", "idle"}) do
  run({{state=state}}, {}, {}, "subscribed")
  local final = state == "error" and "done" or "error"
  run({{state=state, updated_at="2026-11-13T04:00:00Z"}}, {}, {
    {state="working",time="2026-11-13T03:59:59Z"},
    {state=state,time="2026-11-13T04:00:00Z"},
    {state="working",time="2026-11-13T04:00:01Z"},
    {state=final,time="2026-11-13T04:00:02Z"}}, final)
end
-- UTC fractional widths, offset changes across midnight/DST, and nanoseconds.
for _, times in ipairs({
  {"2026-11-13T04:00:00.55Z", "2026-11-13T04:00:00.5Z", "2026-11-13T04:00:00.56Z"},
  {"2026-11-13T04:00:00.5Z", "2026-11-13T04:00:00.500000000Z", "2026-11-13T04:00:00.500000001Z"},
  {"2026-11-13T00:00:00+09:00", "2026-11-12T15:00:00Z", "2026-11-12T15:00:01Z"},
  {"2026-11-01T01:59:59-04:00", "2026-11-01T05:59:58Z", "2026-11-01T01:00:00-05:00"},
  {"2024-03-01T00:00:00+01:00", "2024-02-29T23:00:00Z", "2024-02-29T23:00:01Z"},
}) do
  run({{state="working", updated_at=times[1]}}, {}, {
    {state="error",time=times[2]}, {state="done",time=times[3]}}, "done")
end
run({{state="blocked"}}, {last_exit={exit_code=7}}, {}, "child_exited", nil, "existing")
run({}, {}, {{state="done"}}, "done") -- API 12 omits last_exit
run({{state="working"}}, {}, {{state="idle"}}, "idle_after_working")
run({}, {}, {{state="idle"}}, "subscribed")
run({}, {}, {{state="working"}, {state="idle"}}, "idle_after_working")
run({}, {}, {{state="done", id="child"}}, "subscribed")
run({{id="child",state="done"}}, {}, {}, "subscribed")
run({}, {}, {{state="done",ctx={session_id="session:other",block_id="block:test"}}}, "subscribed")
run({}, {}, {{state="done",ctx={session_id="session:test",block_id="block:other"}}}, "subscribed")
run({}, {}, {{ev={creator_name="other",name="child_exited",exit_code=0}}}, "subscribed")
run({}, {}, {{ev={creator_name="com.superlogical.terminal",name="bell"}}}, "subscribed")
run({}, {}, {{ev={creator_name="com.superlogical.terminal",name="child_exited",exit_code=3}}, {state="blocked"}}, "child_exited")
run({}, {}, {}, "none", false)
run({}, {}, {{type="timer"}}, "timeout")
run({{state="working"}}, {}, {{ev={creator_name="com.superlogical.terminal",name="program_status_removed",ids={""}}}, {state="idle"}}, "subscribed")
-- Startup replay: a queued root removal precedes the working report the snapshot already shows.
run({{state="working", updated_at="2026-11-13T04:00:00.5Z"}}, {}, {
  {ev={creator_name="com.superlogical.terminal",name="program_status_removed",ids={""}}},
  {state="working",time="2026-11-13T04:00:00.5Z"}, {state="idle",time="2026-11-13T04:00:00.8Z"}}, "idle_after_working")
run({{state="done", updated_at="2026-11-13T04:00:00Z"}}, {}, {{state="done",time="2026-11-13T04:00:00Z"}}, "subscribed")
-- A fresh root blocked (an Amp approval dialog) rings, with or without a working baseline.
run({{state="working", updated_at="2026-11-13T04:00:00Z"}}, {}, {{state="blocked",time="2026-11-13T04:00:01Z"}}, "blocked")
run({}, {}, {{state="working"}, {state="blocked"}}, "blocked")
for _, ctx in ipairs({{session_id="session:test",block_id="block:test"}, {}}) do
  run({}, {}, {{type="block_closed",ctx=ctx,ev={session_id="session:test",block_id="block:test"}}}, "block_closed")
  run({}, {}, {{type="session_destroyed",ctx=ctx,ev={session_id="session:test"}}}, "session_destroyed")
end
run({}, {}, {{type="block_closed",ctx={session_id="session:test",block_id="block:test"},ev={}}}, "block_closed")
run({}, {}, {{type="session_destroyed",ctx={session_id="session:test"},ev={}}}, "session_destroyed")
run({}, {}, {{type="block_closed",ev={session_id="session:other",block_id="block:other"},ctx={}}}, "subscribed")
print("PASS " .. count .. " offline listener scenarios")
