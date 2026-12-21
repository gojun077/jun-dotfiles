"""Bounded native startup validation. Creates synthetic panes, never Amp messages.

Requires explicit permission to run against Rex. Every created session is removed.
"""
import json
import pathlib
import subprocess
import tempfile
import time
from datetime import datetime

LISTENER = pathlib.Path(__file__).resolve().parents[1] / "rex-doorbell/listen.lua"


def rex(*args):
    return json.loads(subprocess.check_output(["rex", "--autostart=false", *args], timeout=10))


status = rex("server", "status", "--json")
print(f"Connected Rex API {status['api_revision']}", flush=True)
cases = [
    ("before_status", "done", "attention", "timeout"),
    ("after_status", "done", "attention", "done"),
    ("after_process", "done", "attention", "done"),
    ("before_status", "exit", "existing", "child_exited"),
    ("after_status", "exit", "existing", "child_exited"),
    ("after_process", "exit", "attention", "child_exited"),
    ("after_status", "idle", "attention", "idle_after_working"),
]
with tempfile.TemporaryDirectory(prefix="rex-doorbell-native-") as tmp:
    wrapper = pathlib.Path(tmp) / "startup.lua"
    wrapper.write_text('''
local original = rex.call
local function trigger()
  assert(original("com.superlogical.terminal.write", {
    session_id=rex.args.session, block_id=rex.args.block, args={data=rex.args.signal .. "\\n"}}))
  rex.sleep(0.3) -- test-only widening of the snapshot window, not watcher polling
end
rex.call = function(method, args)
  if method:match("program_status$") and rex.args.stage == "before_status" then trigger() end
  local result, err = original(method, args)
  if (method:match("program_status$") and rex.args.stage == "after_status") or
     (method:match("%.process$") and rex.args.stage == "after_process") then trigger() end
  return result, err
end
dofile(rex.args.source)
''')
    for stage, signal, kind, reason in cases:
        # OSC is emitted only by the disposable worker; no agent/approval involved.
        worker = ('while read state; do [ "$state" = exit ] && exit 7; '
                  'if [ "$state" = idle ]; then printf "\\033]7501;state=working\\033\\\\"; sleep .08; fi; '
                  'printf "\\033]7501;state=%s:app=cursor-agent\\033\\\\" "$state"; done')
        made = rex("new", "doorbell-native-check", "--shell=none", "--keep-open", "--json", "--", "/bin/sh", "-c", worker)
        session = made["session_id"]
        block = made["initial_windows"][0]["block_ids"][0]
        try:
            result = subprocess.run([
                "rex", "--autostart=false", "--timeout", "2s", "do", str(wrapper), "-s", session,
                "--for", "17s", "--fail-fast", "--args", json.dumps({
                    "session": session, "block": block, "seconds": 2,
                    "stage": stage, "signal": signal, "source": str(LISTENER),
                })], capture_output=True, text=True, timeout=8)
            frames = [json.loads(line) for line in result.stdout.splitlines()]
            print(f"{stage}/{signal}: {result.stdout.strip()}", flush=True)
            assert result.returncode == 0, result.stderr
            assert frames[-1]["kind"] == kind and frames[-1]["reason"] == reason, frames
            assert len(frames) == (2 if kind == "attention" else 1), frames
            if kind == "attention":
                assert frames[0]["kind"] == "armed", frames
            if signal == "exit":
                assert frames[-1]["exit_code"] == 7
            else:
                process = rex("block", "call", "-s", session, "-b", block, "process")
                assert not process.get("last_exit"), "interactive emitter unexpectedly exited"
            print(f"PASS {stage}/{signal}: {kind}/{reason}", flush=True)
        finally:
            subprocess.run(["rex", "kill", session], check=True, timeout=10, stdout=subprocess.DEVNULL)
        assert session not in {s["session_id"] for s in rex("ls", "--json")["sessions"]}

def send(session, block, command):
    subprocess.run(["rex", "send", "-s", session, "-b", block, command], check=True, timeout=5)
    subprocess.run(["rex", "send-key", "-s", session, "-b", block, "enter"], check=True, timeout=5)


lifecycle = ["done", "error", "blocked", "idle", "working-blocked", "close", "destroy", "descendant"]
for case in lifecycle:
    worker = ('while read state; do case "$state" in '
              'child) /bin/sh -c "exit 7" ;; '
              '*) printf "\\033]7501;state=%s:app=cursor-agent\\033\\\\" "$state" ;; esac; done')
    made = rex("new", "doorbell-native-lifecycle", "--shell=none", "--keep-open", "--json", "--", "/bin/sh", "-c", worker)
    session = made["session_id"]
    block = made["initial_windows"][0]["block_ids"][0]
    listener = None
    destroyed = False
    try:
        if case in ["done", "error", "blocked", "idle"]:
            send(session, block, case)
            time.sleep(.15)  # allow the synthetic baseline to reach Rex before arming
        elif case == "working-blocked":  # mid-turn worker that then opens an approval dialog
            send(session, block, "working")
            time.sleep(.15)
        for turn in range(2 if case in ["done", "error", "blocked", "idle"] else 1):
            listener = subprocess.Popen([
                "rex", "--autostart=false", "--timeout", "2s", "do", str(LISTENER), "-s", session,
                "--for", "19s", "--fail-fast", "--args", json.dumps({"session": session, "block": block, "seconds": 4})
            ], stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True)
            first = json.loads(listener.stdout.readline())
            assert first["kind"] == "armed", first
            if case in ["done", "error", "blocked", "idle"]:
                assert first["baseline_state"] == (case if turn == 0 else "done"), first
                send(session, block, "working")
                send(session, block, "done")
                expected = {"done"}
            elif case == "working-blocked":
                assert first["baseline_state"] == "working", first
                send(session, block, "blocked")
                expected = {"blocked"}  # must ring before the 4-second deadline, not as timeout
            elif case == "descendant":
                send(session, block, "child")
                time.sleep(2.2)  # exceeds --timeout; neither child exit nor request timeout may finish the watch
                assert listener.poll() is None
                send(session, block, "done")
                expected = {"done"}
            elif case == "close":
                rex("run", "-s", session, "--shell=none", "--json", "--", "/bin/sleep", "30")
                subprocess.run(["rex", "block", "close", "-s", session, block], check=True, timeout=5)
                expected = {"block_closed"}
            else:
                subprocess.run(["rex", "kill", session], check=True, timeout=5)
                destroyed = True
                expected = {"block_closed", "session_destroyed"}  # Rex closes blocks before destroying their session
            stdout, stderr = listener.communicate(timeout=7)
            frames = [json.loads(line) for line in stdout.splitlines()]
            assert listener.returncode == 0, stderr
            assert len(frames) == 1 and frames[0]["kind"] == "attention" and frames[0]["reason"] in expected, frames
            if case in ["done", "error", "blocked", "idle", "working-blocked"]:
                assert datetime.fromisoformat(frames[0]["reported_at"]) > datetime.fromisoformat(first["baseline_updated_at"]), frames
            print(f"PASS lifecycle/{case}/turn{turn + 1}: {first} => {frames[0]}", flush=True)
    finally:
        if listener and listener.poll() is None:
            listener.terminate()
            listener.communicate(timeout=3)
        if not destroyed:
            subprocess.run(["rex", "kill", session], check=True, timeout=5, stdout=subprocess.DEVNULL)
    assert session not in {s["session_id"] for s in rex("ls", "--json")["sessions"]}
print(f"PASS {len(cases) + len(lifecycle)} native cases (four exercise two turns); all created sessions removed", flush=True)
