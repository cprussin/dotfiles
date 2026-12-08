"""Each systemd unit's share of crux's NVIDIA card, for processes that can't
ask the driver themselves.

The CI runners have a PID namespace of their own (domicile-ci.nix,
PrivatePIDs), and the driver names processes by their host PID, so
`nvidia-smi pmon` run inside a job lists no process at all. This runs in the
host's namespace, maps each GPU process to the unit whose cgroup holds it,
and keeps running totals per unit in one world-readable file. A job reads
the file twice and divides: its own share over that time, with no PID and
nothing of any other unit's beyond a number.

The file, rewritten after every sample:

    {"samples": <samples taken>,
     "units": {"<unit>": {"smSeconds": <sum of sm %>, "sm": <last sm %>,
                          "fbMib": <last memory>}}}

A unit with no process on the card in a sample adds nothing that sample, so
a unit's average busy between two readings is
    (smSeconds₂ - smSeconds₁) / (samples₂ - samples₁).
"""

import json
import os
import subprocess
import sys
import time


def unit_of(cgroup):
    """The unit a /proc/<pid>/cgroup line names: its last component that is
    a service or scope, which is what a process inside the unit sees too."""
    for line in cgroup.splitlines():
        if line.startswith("0::"):
            for part in reversed(line[3:].split("/")):
                if part.endswith((".service", ".scope")):
                    return part
    return None


def parse(pmon):
    """[(pid, sm, fb)] from `nvidia-smi pmon -c 1 -s um`, by its header's
    column names: they differ between drivers. A "-" is nothing."""
    lines = pmon.splitlines()
    if not lines:
        return []
    header = lines[0].lstrip("#").split()
    rows = []
    for line in lines:
        if line.startswith("#"):
            continue
        row = dict(zip(header, line.split()))
        if not row.get("pid", "-").isdigit():
            continue

        def number(column):
            value = row.get(column, "-")
            return int(value) if value.isdigit() else 0

        rows.append((int(row["pid"]), number("sm"), number("fb")))
    return rows


def sample(state, rows, read_cgroup):
    """Adds one sample's rows to `state`, by unit."""
    state["samples"] += 1
    now = {}
    for pid, sm, fb in rows:
        try:
            unit = unit_of(read_cgroup(pid))
        except OSError:
            # Gone since pmon saw it.
            continue
        if unit is None:
            continue
        sm_total, fb_total = now.get(unit, (0, 0))
        now[unit] = (sm_total + sm, fb_total + fb)
    for unit, totals in state["units"].items():
        totals["sm"], totals["fbMib"] = now.pop(unit, (0, 0))
        totals["smSeconds"] += totals["sm"]
    for unit, (sm, fb) in now.items():
        state["units"][unit] = {"smSeconds": sm, "sm": sm, "fbMib": fb}


def read_cgroup(pid):
    with open(f"/proc/{pid}/cgroup") as file:
        return file.read()


def write(path, state):
    with open(f"{path}.new", "w") as file:
        json.dump(state, file)
    os.chmod(f"{path}.new", 0o644)
    os.replace(f"{path}.new", path)


def main(nvidia_smi, path):
    state = {"samples": 0, "units": {}}
    while True:
        # pmon samples over about a second itself, so this is the pace.
        pmon = subprocess.run(
            [nvidia_smi, "pmon", "-c", "1", "-s", "um"], check=True, capture_output=True, text=True
        ).stdout
        sample(state, parse(pmon), read_cgroup)
        write(path, state)
        time.sleep(0.2)


if __name__ == "__main__":
    main(sys.argv[1], sys.argv[2])
