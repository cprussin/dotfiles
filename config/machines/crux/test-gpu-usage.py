"""Checks gpu-usage.py's parsing and per-unit totals without a card.

Usage: python3 test-gpu-usage.py <path to gpu-usage.py>
"""

import importlib.util
import sys

spec = importlib.util.spec_from_file_location("gpu_usage", sys.argv[1])
gpu_usage = importlib.util.module_from_spec(spec)
spec.loader.exec_module(gpu_usage)

failures = []


def check(name, got, want):
    if got != want:
        failures.append(f"{name}: got {got!r}, want {want!r}")


# Driver 580's columns, as crux printed them on 2026-12-08.
PMON = """# gpu         pid   type     sm    mem    enc    dec    jpg    ofa     fb   ccpm    command
# Idx           #    C/G      %      %      %      %      %      %     MB     MB    name
    0     1034636     G     37     12      -      -      -      -    210      0    .qemu-system-x8
    0     1034637     G      5      1      -      -      -      -     30      0    .qemu-system-x8
    0        2201     C      -      -      -     20      -      -    500      0    ffmpeg
    0        2202     C      4      -      -      -      -      -     64      0    ffmpeg
"""
IDLE = """# gpu         pid   type     sm    mem    enc    dec    jpg    ofa     fb   ccpm    command
# Idx           #    C/G      %      %      %      %      %      %     MB     MB    name
    0          -     -      -      -      -      -      -      -    -    -    -
"""

check("parse", gpu_usage.parse(PMON), [(1034636, 37, 210, 0), (1034637, 5, 30, 0), (2201, None, 500, 20), (2202, 4, 64, 0)])
check("parse idle", gpu_usage.parse(IDLE), [])
check("parse nothing", gpu_usage.parse(""), [])
check("a warning before the header", gpu_usage.parse("Warning: persistence mode is off\n" + PMON)[0], (1034636, 37, 210, 0))

check("unit", gpu_usage.unit_of("0::/system.slice/github-runner-domicile.service\n"), "github-runner-domicile.service")
check(
    "a sub-cgroup counts for its service",
    gpu_usage.unit_of("0::/system.slice/podman-frigate.service/libpod-payload-1/init.scope\n"),
    "podman-frigate.service",
)
check("no unit", gpu_usage.unit_of("0::/\n"), None)
check("a user's session is no service", gpu_usage.unit_of("0::/user.slice/user-1000.slice/user@1000.service/app.slice/x.scope\n"), None)

CGROUPS = {
    1034636: "0::/system.slice/github-runner-domicile.service\n",
    1034637: "0::/system.slice/github-runner-domicile-pr.service\n",
    2201: "0::/system.slice/frigate.service\n",
    2202: "0::/system.slice/frigate.service\n",
}


def read(pid):
    if pid not in CGROUPS:
        raise FileNotFoundError(pid)
    return CGROUPS[pid]


state = {"samples": 0, "units": {}}
gpu_usage.sample(state, gpu_usage.parse(PMON), read)
gpu_usage.sample(state, gpu_usage.parse(IDLE), read)
gpu_usage.sample(state, gpu_usage.parse(PMON), read)
check("samples", state["samples"], 3)
check(
    "runner",
    state["units"]["github-runner-domicile.service"],
    {"smPercentSum": 74, "sm": 37, "fbMib": 210, "smSamples": 2},
)
check("sandbox runner", state["units"]["github-runner-domicile-pr.service"], {"smPercentSum": 10, "sm": 5, "fbMib": 30, "smSamples": 2})
check("only the runners are published", sorted(state["units"]), ["github-runner-domicile-pr.service", "github-runner-domicile.service"])
check("everything else is one total", state["others"], {"smPercentSum": 8, "sm": 4, "fbMib": 564, "videoPercentSum": 40, "video": 20, "sessionsSmPercentSum": 0})

# A runner whose sm pmon never gives ("-") adds 0 and no sample.
DASH = PMON.replace("    0     1034637     G      5 ", "    0     1034637     G      - ")
blind = {"samples": 0, "units": {}}
gpu_usage.sample(blind, gpu_usage.parse(DASH), read)
check("no sm sample", blind["units"]["github-runner-domicile-pr.service"], {"smPercentSum": 0, "sm": 0, "fbMib": 30, "smSamples": 0})

# A session's process on the card counts in `others` and in its sessions' part.
SESSION = {**CGROUPS, 2202: "0::/user.slice/user-1000.slice/session-2.scope\n"}
mine = {"samples": 0, "units": {}}
gpu_usage.sample(mine, gpu_usage.parse(PMON), SESSION.__getitem__)
check("a session's use", (mine["others"]["smPercentSum"], mine["others"]["sessionsSmPercentSum"]), (4, 4))

# A process gone before its cgroup is read counts for no runner, only in `others`.
CGROUPS.pop(1034636)
gpu_usage.sample(state, gpu_usage.parse(PMON), read)
check("gone", state["units"]["github-runner-domicile.service"], {"smPercentSum": 74, "sm": 0, "fbMib": 0, "smSamples": 2})
check("gone counts as someone else's", state["others"], {"smPercentSum": 49, "sm": 41, "fbMib": 774, "videoPercentSum": 60, "video": 20, "sessionsSmPercentSum": 0})

# The night view: written only while root's flag is up and Frigate's cgroup
# is gone, removed otherwise, never left stale, and with totals of its own
# begun when it opens, never the service's since it started.
import json
import os
import tempfile

with tempfile.TemporaryDirectory() as tmp:
    flag = os.path.join(tmp, "cameras-off")
    frigate = os.path.join(tmp, "frigate.service")
    night = os.path.join(tmp, "units.json")
    rows = gpu_usage.parse(PMON)
    CGROUPS[1034636] = "0::/system.slice/github-runner-domicile.service\n"

    def step(view, before):
        return gpu_usage.step_night(night, flag, view, rows, before, read, frigate)

    def shown():
        with open(night) as file:
            return json.load(file)

    view = step(None, False)
    check("no flag, no view", (view, os.path.exists(night)), (None, False))
    open(flag, "w").close()
    view = step(None, False)
    check("closed before pmon: no sample counts", (view, os.path.exists(night)), (None, False))
    view = step(None, True)
    first = shown()
    check("its own count from when it opened", first["samples"], 1)
    check("its own totals", first["others"]["smPercentSum"], 4)
    check("readable by the directory's group", oct(os.stat(night).st_mode & 0o777), "0o644")
    view = step(view, True)
    check("counting on", (shown()["samples"], shown()["epoch"]), (2, first["epoch"]))
    os.mkdir(frigate)
    view = step(view, True)
    check("gone once Frigate runs", (view, os.path.exists(night)), (None, False))
    os.rmdir(frigate)
    view = step(view, True)
    check("begun afresh when it opens again", shown()["samples"], 1)
    os.remove(flag)
    view = step(view, True)
    check("gone once the flag goes", (view, os.path.exists(night)), (None, False))
    os.mkdir(flag)
    view = step(None, True)
    check("a directory isn't the flag", (view, os.path.exists(night)), (None, False))

# A pmon that keeps failing ends the service (for systemd's fresh start),
# after FAILURES_BEFORE_EXIT tries, and writes nothing. Sleeps are skipped.
with tempfile.TemporaryDirectory() as tmp:
    failing = os.path.join(tmp, "nvidia-smi")
    with open(failing, "w") as f:
        f.write("#!/bin/sh\nexit 255\n")
    os.chmod(failing, 0o755)
    calls = []
    real_sleep = gpu_usage.time.sleep
    gpu_usage.time.sleep = lambda seconds: calls.append(seconds)
    try:
        gpu_usage.main(failing, os.path.join(tmp, "units.json"))
        check("a failing pmon exits", "returned", "exited")
    except SystemExit as exit:
        check("a failing pmon exits 1", exit.code, 1)
    finally:
        gpu_usage.time.sleep = real_sleep
    check("after that many tries", calls.count(1), gpu_usage.FAILURES_BEFORE_EXIT - 1)
    check("having written nothing", os.path.exists(os.path.join(tmp, "units.json")), False)

for failure in failures:
    print(f"FAIL {failure}")
print(f"{'FAILED' if failures else 'ok'}: gpu-usage")
sys.exit(1 if failures else 0)
