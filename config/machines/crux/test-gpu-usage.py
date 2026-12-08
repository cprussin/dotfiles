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
    0        2201     C      -      -      -     20      -      -    500      0    ffmpeg
    0        2202     C      4      -      -      -      -      -     64      0    ffmpeg
"""
IDLE = """# gpu         pid   type     sm    mem    enc    dec    jpg    ofa     fb   ccpm    command
# Idx           #    C/G      %      %      %      %      %      %     MB     MB    name
    0          -     -      -      -      -      -      -      -    -    -    -
"""

check("parse", gpu_usage.parse(PMON), [(1034636, 37, 210), (2201, 0, 500), (2202, 4, 64)])
check("parse idle", gpu_usage.parse(IDLE), [])
check("parse nothing", gpu_usage.parse(""), [])

check("unit", gpu_usage.unit_of("0::/system.slice/github-runner-domicile.service\n"), "github-runner-domicile.service")
check(
    "unit of a nested cgroup",
    gpu_usage.unit_of("0::/system.slice/podman-frigate.service/libpod-payload-1/init.scope\n"),
    "init.scope",
)
check("no unit", gpu_usage.unit_of("0::/\n"), None)

CGROUPS = {
    1034636: "0::/system.slice/github-runner-domicile.service\n",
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
    {"smSeconds": 74, "sm": 37, "fbMib": 210},
)
check("frigate sums its processes", state["units"]["frigate.service"], {"smSeconds": 8, "sm": 4, "fbMib": 564})

# A process gone before its cgroup is read counts for nobody.
CGROUPS.pop(2201)
CGROUPS.pop(2202)
gpu_usage.sample(state, gpu_usage.parse(PMON), read)
check("gone", state["units"]["frigate.service"], {"smSeconds": 8, "sm": 0, "fbMib": 0})

for failure in failures:
    print(f"FAIL {failure}")
print(f"{'FAILED' if failures else 'ok'}: gpu-usage")
sys.exit(1 if failures else 0)
