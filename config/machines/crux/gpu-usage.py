"""Each systemd unit's share of crux's NVIDIA card, for processes that can't
ask the driver themselves.

The CI runners have a PID namespace of their own (domicile-ci.nix,
PrivatePIDs), and the driver names processes by their host PID, so
`nvidia-smi pmon` run inside a job lists no process at all. This runs in the
host's namespace, maps each GPU process to the unit whose cgroup holds it,
and keeps running totals for the CI runners' units in one file, readable
only by the person (gpu-usage.nix): never by the sandboxed runners, which
run pull requests' code, since `others` follows Frigate's work, and so what
the cameras see. A job reads the file twice and divides: its own
share over that time.

A second file, the night view, in the same shape but with totals of its
own begun afresh each time it opens (never the service's, which hold the
cameras' work since it started), is written only while a benchmark night
is on with the cameras stopped: root's camera check
(benchmark-quiet.nix) keeps a flag for that, and Frigate's own cgroup is
looked for at every sample besides, so the view goes the moment the
cameras start. The night view's directory is readable by the CI group, so
the sandboxed runner that measures a night (cprussin/domicile's
benchmarks.yml) can read it, but only when `others` holds no camera's work. Only the runners' units are written by name.
Everything else on the card (other services such as Frigate's decoders,
anyone's session, a process whose cgroup couldn't be read) is one unnamed
total, `others`, so a benchmark can show what shared the card with it.

The file, rewritten after every sample:

    {"epoch": <when this service started>, "time": <when this was written>,
     "samples": <samples taken>,
     "units": {"<unit>": {"smPercentSum": <sum of sm %>, "sm": <last sm %>,
                          "fbMib": <last memory>,
                          "smSamples": <samples where pmon gave its sm>}},
     "others": {"smPercentSum": ..., "sm": ..., "fbMib": ...,
                "videoPercentSum": <sum of enc + dec + jpg %>,
                "video": <last enc + dec + jpg %>,
                "sessionsSmPercentSum": <the part of smPercentSum from
                                         anyone's session, user.slice>}}

pmon prints "-" for a process's sm when the driver has no sample of it: that
adds 0, and `smSamples` doesn't count it, so a reader can tell a card that
never reports sm from an idle one.

A unit with no process on the card in a sample adds nothing that sample, so
a unit's average busy between two readings of one epoch is
    (smPercentSum₂ - smPercentSum₁) / (samples₂ - samples₁).
Readings of two epochs straddle a restart and can't be compared.
"""

import json
import os
import subprocess
import sys
import time


# The units whose share is published: the domicile CI runners'.
PUBLISHED = ("github-runner-domicile",)


def unit_of(cgroup):
    """The system service a /proc/<pid>/cgroup line puts the process in: the
    component right under system.slice, so a process in a sub-cgroup of the
    service counts for the service. None outside system.slice."""
    for line in cgroup.splitlines():
        if line.startswith("0::/system.slice/"):
            unit = line[len("0::/system.slice/"):].split("/")[0]
            if unit.endswith(".service"):
                return unit
    return None


def parse(pmon):
    """[(pid, sm, fb, video)] from `nvidia-smi pmon -c 1 -s um`, by its header's
    column names: they differ between drivers. A "-" is nothing, but sm's is
    None: no sample, not idle."""
    lines = pmon.splitlines()
    headers = [line for line in lines if line.startswith("#")]
    if not headers:
        return []
    header = headers[0].lstrip("#").split()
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

        sm = row.get("sm", "-")
        video = number("enc") + number("dec") + number("jpg")
        rows.append((int(row["pid"]), int(sm) if sm.isdigit() else None, number("fb"), video))
    return rows


def sample(state, rows, read_cgroup):
    """Adds one sample's rows to `state`, by unit."""
    state["samples"] += 1
    now = {}
    others_sm, others_fb, others_video = 0, 0, 0
    sessions_sm = 0
    for pid, sm, fb, video in rows:
        try:
            cgroup = read_cgroup(pid)
            unit = unit_of(cgroup)
        except OSError:
            # Gone since pmon saw it: whose it was is unknown, so it counts
            # as someone else's, never as a runner's (a runner's own process
            # that ended between the two reads lands here too).
            cgroup, unit = "", None
        if unit is None or not unit.startswith(PUBLISHED):
            others_sm += sm or 0
            others_fb += fb
            others_video += video
            if "0::/user.slice/" in cgroup:
                sessions_sm += sm or 0
            continue
        sm_total, fb_total, known = now.get(unit, (0, 0, False))
        now[unit] = (sm_total + (sm or 0), fb_total + fb, known or sm is not None)
    others = state.setdefault("others", new_others())
    others["sm"], others["fbMib"], others["video"] = others_sm, others_fb, others_video
    others["smPercentSum"] += others_sm
    others["videoPercentSum"] += others_video
    # Of those, anyone's session's (user.slice): a person at crux using the
    # card, which a benchmark holds against a night outright.
    others["sessionsSmPercentSum"] += sessions_sm
    for unit, totals in state["units"].items():
        totals["sm"], totals["fbMib"], known = now.pop(unit, (0, 0, False))
        totals["smPercentSum"] += totals["sm"]
        totals["smSamples"] = totals.get("smSamples", 0) + known
    for unit, (sm, fb, known) in now.items():
        state["units"][unit] = {"smPercentSum": sm, "sm": sm, "fbMib": fb, "smSamples": int(known)}


def new_others():
    return {"smPercentSum": 0, "sm": 0, "fbMib": 0, "videoPercentSum": 0, "video": 0, "sessionsSmPercentSum": 0}


def read_cgroup(pid):
    with open(f"/proc/{pid}/cgroup") as file:
        return file.read()


def write(path, state):
    state["time"] = time.time()
    with open(f"{path}.new", "w") as file:
        json.dump(state, file)
    os.chmod(f"{path}.new", 0o644)
    os.replace(f"{path}.new", path)


# Frigate's service, whose cgroup exists while any of it runs.
FRIGATE = "/sys/fs/cgroup/system.slice/frigate.service"


def night_open(flag, frigate=FRIGATE):
    """Whether the night view may be written: root's flag that a night has
    the cameras stopped is there, and nothing of Frigate runs."""
    return os.path.isfile(flag) and not os.path.lexists(frigate)


def remove(path):
    try:
        os.remove(path)
    except FileNotFoundError:
        pass


def step_night(night, flag, night_state, rows, opened_before, read=None, frigate=FRIGATE):
    """The night view's next state, or None once it is closed (its file
    removed, never left stale). The view keeps totals of its own, begun
    afresh each time it opens: the service's totals hold everything since
    it started, the cameras' work and anyone's sessions' with it. A sample
    counts only if the view was open before pmon ran and still is after,
    so none from before the cameras stopped gets in."""
    read = read or read_cgroup
    if opened_before and night_open(flag, frigate):
        if night_state is None:
            night_state = {"epoch": time.time(), "samples": 0, "units": {}, "others": new_others()}
        sample(night_state, rows, read)
        write(night, night_state)
        # Checked again once written: Frigate starting between the check
        # and the write takes the view away at once, not a sample later.
        if night_open(flag, frigate):
            return night_state
    remove(night)
    return None


# A run of failed pmon calls this long ends the service, so systemd starts it
# again: one started before the driver made /dev/nvidia* (a boot) keeps its
# device sandbox shut to them, and only a new start opens it.
FAILURES_BEFORE_EXIT = 30


def main(nvidia_smi, path, night=None, flag=None):
    state = {"epoch": time.time(), "samples": 0, "units": {}, "others": new_others()}
    night_state = None
    failures = 0
    while True:
        opened_before = night is not None and night_open(flag)
        # pmon samples over about a second itself, so this is the pace.
        try:
            pmon = subprocess.run(
                [nvidia_smi, "pmon", "-c", "1", "-s", "um"], capture_output=True, text=True, timeout=10
            )
        except subprocess.TimeoutExpired:
            print("nvidia-smi pmon hung for 10 s", file=sys.stderr, flush=True)
            failures += 1
            if failures >= FAILURES_BEFORE_EXIT:
                print(f"nvidia-smi pmon failed {failures} times in a row: exiting for a fresh start", file=sys.stderr, flush=True)
                sys.exit(1)
            continue
        if pmon.returncode == 0:
            failures = 0
            rows = parse(pmon.stdout)
            sample(state, rows, read_cgroup)
            write(path, state)
            if night is not None:
                # The night view is for one job: its trouble mustn't stop
                # the file every runner reads.
                try:
                    night_state = step_night(night, flag, night_state, rows, opened_before)
                except OSError as error:
                    print(f"night view: {error}", file=sys.stderr, flush=True)
                    night_state = None
                    try:
                        remove(night)
                    except OSError:
                        pass
        else:
            # Not a sample: the totals would claim a second nobody measured.
            print(f"nvidia-smi pmon failed ({pmon.returncode}): {pmon.stderr.strip()}", file=sys.stderr, flush=True)
            failures += 1
            if failures >= FAILURES_BEFORE_EXIT:
                print(f"nvidia-smi pmon failed {failures} times in a row: exiting for a fresh start", file=sys.stderr, flush=True)
                sys.exit(1)
            time.sleep(1)
        time.sleep(0.2)


if __name__ == "__main__":
    main(*sys.argv[1:])
