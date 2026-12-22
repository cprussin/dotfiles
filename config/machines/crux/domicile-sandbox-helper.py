"""The root helper that keeps domicile's CI sandbox apart from its trusted trees.

Run by domicile-sandbox.nix, which is where the why is written down: one
connection per request on a unix socket only the CI users can reach, one line
in, lines out, the last one `ok <value>` or `error <reason>`.

Who is asking is never taken from the request.  It is the kernel's: the
socket's peer credentials give a uid and a pid, the pid's cgroup names the
systemd unit it runs in, and that unit's InvocationID tells one start of it
from the next.  The request only says what is wanted.

  snapshot <slot>              a trusted runner, after building in a tree
  bind <repo> <event> <pr> <run>  a sandbox runner's job-started hook, once
  clone <pin> [<snapshot>]     a sandbox job, after its hook bound it
  gc                           root, from the timer

No shebang: domicile-sandbox.nix wraps it with the interpreter.  Every outside
effect goes through `System`, so the test drives the decisions against a fake
one; run it with `python3 test-domicile-sandbox-helper.py`.
"""

import json
import os
import re
import contextlib
import fcntl
import signal
import socket
import stat
import struct
import subprocess
import sys
import time
import urllib.request

SLOT = re.compile(r"^tree-[0-9]+$")
PIN = re.compile(r"^[0-9a-f]{40}$")
DIGITS = re.compile(r"^[1-9][0-9]{0,15}$")
SNAPSHOT_NAME = re.compile(r"^ci-[0-9]{8}T[0-9]{6}Z(-[0-9]+)?$")
# What a stamp may carry into a ZFS user property.  A stamp is written by a
# trusted build, but it is read off a disk and so is checked like anything else.
STAMP = re.compile(r"^[A-Za-z0-9._:+/=-]{1,200}$")

GIB = 1024 * 1024 * 1024

# socket(7); Python names it only on some builds.
SO_PEERPIDFD = getattr(socket, "SO_PEERPIDFD", 77)


class Refused(Exception):
    """A request this helper will not carry out; the message goes to the caller."""


class Busy(Refused):
    """The clone is another live start's; `clone` waits a while for it to end."""


class Config:
    def __init__(self, env):
        self.pool_dataset = env["TREES_DATASET"]  # e.g. tank-fast/chromium
        self.sandbox_dataset = env["SANDBOX_DATASET"]  # e.g. tank-fast/domicile-sandbox
        self.trees_root = env["TREES_ROOT"]  # e.g. /build/trees
        self.trusted_user = env["TRUSTED_USER"]
        self.sandbox_user = env["SANDBOX_USER"]
        self.trusted_units = set(env["TRUSTED_UNITS"].split())
        self.sandbox_units = set(env["SANDBOX_UNITS"].split())
        self.state_dir = env["STATE_DIR"]
        self.repository = env["REPOSITORY"]
        self.min_free = int(env.get("MIN_FREE_GIB", "100")) * GIB
        self.keep = int(env.get("KEEP_SNAPSHOTS", "2"))
        self.idle_days = int(env.get("IDLE_DAYS", "7"))
        self.run_days = int(env.get("RUN_DAYS", "1"))
        # How long after its last job a clone may be destroyed for another's
        # room: longer than a cold build plus the wait for the next runner.
        self.evict_after = int(env.get("EVICT_AFTER_HOURS", "12")) * 3600
        # How long a job waits for the start that holds its clone to end.  A
        # pull request's engine job is queued the moment its build job ends,
        # and often lands on the other runner while the build's runner is
        # still stopping: that start ends seconds later, as an ephemeral
        # runner's does.  A job that is really still running does not.
        self.handover = int(env.get("HANDOVER_SECONDS", "300"))


class System:
    """Everything outside this process.  The test replaces it."""

    def run(self, *argv):
        done = subprocess.run(argv, capture_output=True, text=True)
        if done.returncode != 0:
            raise Refused(f"{argv[0]} {argv[1] if len(argv) > 1 else ''} failed: {done.stderr.strip()}")
        return done.stdout

    def zfs(self, *args):
        return self.run("zfs", *args)

    def read(self, path):
        try:
            with open(path) as handle:
                return handle.read()
        except (FileNotFoundError, NotADirectoryError):
            return None

    def read_owned(self, path, uid):
        """A file in a tree, read as root: only a regular file, owned by the
        user who owns the tree, and never through a link -- or a stamp could
        be pointed at a root-only file and copied into a world-readable ZFS
        property."""
        try:
            fd = os.open(path, os.O_RDONLY | os.O_NOFOLLOW | os.O_NONBLOCK)
        except (FileNotFoundError, NotADirectoryError):
            return None
        except OSError as error:
            raise Refused(f"{path} is not a plain file: {error.strerror}") from error
        with os.fdopen(fd) as handle:
            info = os.fstat(handle.fileno())
            if not stat.S_ISREG(info.st_mode) or info.st_uid != uid:
                raise Refused(f"{path} is not a plain file of the tree's owner")
            return handle.read(4096)

    def write(self, path, text):
        os.makedirs(os.path.dirname(path), mode=0o700, exist_ok=True)
        temp = f"{path}.new"
        with open(temp, "w") as handle:
            handle.write(text)
        os.replace(temp, path)

    def remove(self, path):
        try:
            os.unlink(path)
        except FileNotFoundError:
            pass

    @contextlib.contextmanager
    def namespace(self, pid):
        """The mount namespace of `pid`, held open for the block -- so every
        command run in it reaches that namespace, whatever becomes of the pid.
        Never the helper's own: a pid reused by a host process must not turn
        a mount meant for one unit into a mount on the host."""
        fd = os.open(f"/proc/{pid}/ns/mnt", os.O_RDONLY | os.O_CLOEXEC)
        try:
            if os.fstat(fd).st_ino == os.stat("/proc/self/ns/mnt").st_ino:
                raise Refused(f"process {pid} is in the host's mount namespace")
            yield fd
        finally:
            os.close(fd)

    def run_in(self, namespace, *argv):
        done = subprocess.run(
            ("nsenter", f"--mount=/proc/self/fd/{namespace}", "--", *argv),
            capture_output=True, text=True, pass_fds=(namespace,),
        )
        if done.returncode != 0:
            raise Refused(f"{argv[0]} failed: {done.stderr.strip()}")
        return done.stdout

    @contextlib.contextmanager
    def lock(self, path):
        """Held for the block: one request at a time per clone.  The socket
        runs a helper per connection, so two jobs of one pull request can ask
        at once."""
        os.makedirs(os.path.dirname(path), mode=0o700, exist_ok=True)
        with open(path, "a") as handle:
            fcntl.flock(handle, fcntl.LOCK_EX)
            yield

    @contextlib.contextmanager
    def try_lock(self, path):
        """Like `lock`, but yields False at once when another request holds
        it.  For taking a second clone's lock while holding one's own: a
        blocking take could wait on a request that waits on this one."""
        os.makedirs(os.path.dirname(path), mode=0o700, exist_ok=True)
        with open(path, "a") as handle:
            try:
                fcntl.flock(handle, fcntl.LOCK_EX | fcntl.LOCK_NB)
            except BlockingIOError:
                yield False
                return
            yield True

    def unit_property(self, unit, name):
        return self.run("systemctl", "show", "--property", name, "--value", unit).strip()

    def uid(self, user):
        import pwd

        entry = pwd.getpwnam(user)
        return entry.pw_uid, entry.pw_gid

    def now(self):
        return time.time()

    def sleep(self, seconds):
        time.sleep(seconds)

    def pull_request_state(self, repository, number):
        request = urllib.request.Request(
            f"https://api.github.com/repos/{repository}/pulls/{number}",
            headers={"Accept": "application/vnd.github+json", "User-Agent": "crux-sandbox-gc"},
        )
        with urllib.request.urlopen(request, timeout=30) as response:
            return json.load(response)["state"]


class Caller:
    def __init__(self, uid, unit, invocation):
        self.uid = uid
        self.unit = unit
        self.invocation = invocation


def caller_of(system, uid, pid):
    """The unit a peer runs in, from its cgroup, and which start of that unit.

    Only a process directly in a unit's own cgroup counts: a job cannot make
    cgroups of its own (nothing is delegated to these units), so a deeper path
    is not one of them.
    """
    if uid == 0:
        return Caller(0, None, None)
    cgroups = system.read(f"/proc/{pid}/cgroup") or ""
    match = re.search(r"^0::/system\.slice/([A-Za-z0-9@._-]+\.service)$", cgroups, re.M)
    if match is None:
        raise Refused("this socket answers only the CI runner units")
    unit = match.group(1)
    invocation = system.unit_property(unit, "InvocationID")
    if not re.fullmatch(r"[0-9a-f]{32}", invocation):
        raise Refused(f"{unit} has no invocation")
    return Caller(uid, unit, invocation)


def require_trusted(config, system, caller):
    if caller.unit not in config.trusted_units or caller.uid != system.uid(config.trusted_user)[0]:
        raise Refused("only a trusted runner may do that")


def require_sandbox(config, system, caller):
    if caller.unit not in config.sandbox_units or caller.uid != system.uid(config.sandbox_user)[0]:
        raise Refused("only a sandbox runner may do that")


# --- snapshots of the trusted trees --------------------------------------------


def slot_dataset(config, slot):
    return f"{config.pool_dataset}/{slot}"


def stamp(system, path, pattern, uid):
    text = system.read_owned(path, uid)
    if text is None:
        return None
    first = (text.splitlines() or [""])[0].strip()
    return first if pattern.fullmatch(first) else None


def tree_snapshots(config, system):
    """Every CI snapshot of every tree, oldest first: (name, slot, pin, clones)."""
    out = system.zfs(
        "list", "-H", "-p", "-t", "snapshot", "-r", "-d", "2", "-s", "createtxg",
        "-o", "name,domicile:pin,clones", config.pool_dataset,
    )
    snapshots = []
    for line in out.splitlines():
        name, pin, clones = (line.split("\t") + ["", ""])[:3]
        dataset, _, label = name.partition("@")
        slot = dataset.rpartition("/")[2]
        if dataset != slot_dataset(config, slot) or not SLOT.fullmatch(slot):
            continue
        if not SNAPSHOT_NAME.fullmatch(label):
            continue
        snapshots.append((name, slot, pin if PIN.fullmatch(pin) else None, clones not in ("", "-")))
    return snapshots


def kept_snapshots(config, system):
    """Each tree's newest `keep` snapshots: what a clone may stand on."""
    by_slot = {}
    for snapshot in tree_snapshots(config, system):
        by_slot.setdefault(snapshot[1], []).append(snapshot[0])
    return {name for names in by_slot.values() for name in names[-config.keep :]}


def prune(config, system):
    """Keep each tree's newest `keep` snapshots and any a clone still stands on."""
    by_slot = {}
    for snapshot in tree_snapshots(config, system):
        by_slot.setdefault(snapshot[1], []).append(snapshot)
    for snapshots in by_slot.values():
        for name, _, _, cloned in snapshots[: max(0, len(snapshots) - config.keep)]:
            if not cloned:
                try:
                    system.zfs("destroy", name)
                except Refused as error:  # most likely cloned since it was listed
                    print(f"kept {name}: {error}", file=sys.stderr)


def snapshot(config, system, caller, slot):
    require_trusted(config, system, caller)
    if not SLOT.fullmatch(slot):
        raise Refused(f"{slot!r} is not a tree slot")
    dataset = slot_dataset(config, slot)
    if system.zfs("list", "-H", "-o", "name", dataset).strip() != dataset:
        raise Refused(f"{dataset} is not a dataset")
    tree = f"{config.trees_root}/{slot}"
    owner, _ = system.uid(config.trusted_user)
    properties = []
    pin = stamp(system, f"{tree}/.domicile-synced-pin", PIN, owner)
    if pin is not None:
        properties += ["-o", f"domicile:pin={pin}"]
    series = stamp(system, f"{tree}/.domicile-series-stamp", STAMP, owner)
    if series is not None:
        properties += ["-o", f"domicile:series={series}"]
    label = "ci-" + time.strftime("%Y%m%dT%H%M%SZ", time.gmtime(system.now()))
    taken = {name for name, *_ in tree_snapshots(config, system)}
    name = f"{dataset}@{label}"
    count = 1
    while name in taken:
        count += 1
        name = f"{dataset}@{label}-{count}"
    system.zfs("snapshot", *properties, name)
    prune(config, system)
    return name


# --- one sandbox job's own clone ------------------------------------------------


def binding_path(config, unit):
    return f"{config.state_dir}/bindings/{unit}"


def lease_path(config, key):
    return f"{config.state_dir}/leases/{key}"


def bind(config, system, caller, repository, event, number, run_id):
    """Which clone this start of a sandbox runner may have, said once.

    The runner's job-started hook says it before any of the job's own steps
    run, and a second `bind` from the same start is refused -- so whatever the
    job does afterwards, it cannot rename itself into another pull request's
    clone.  The runner is ephemeral: its next job is a new start with a new
    InvocationID, and a new binding.
    """
    require_sandbox(config, system, caller)
    if repository != config.repository:
        raise Refused(f"{repository!r} is not {config.repository}")
    if not DIGITS.fullmatch(run_id):
        raise Refused(f"{run_id!r} is not a run id")
    if event == "pull_request":
        if not DIGITS.fullmatch(number):
            raise Refused(f"{number!r} is not a pull request number")
        key = f"pr-{number}"
    else:
        key = f"run-{run_id}"
    path = binding_path(config, caller.unit)
    held = (system.read(path) or "").split()
    if held and held[0] == caller.invocation:
        raise Refused(f"{caller.unit} is already bound to {held[1]} for this job")
    system.write(path, f"{caller.invocation} {key}\n")
    return key


def bound_key(config, system, caller):
    held = (system.read(binding_path(config, caller.unit)) or "").split()
    if len(held) != 2 or held[0] != caller.invocation:
        raise Refused(f"{caller.unit} has not been bound for this job")
    return held[1]


def live(system, holder):
    """Whether a lease's holder -- `<unit> <invocation>` -- is still that start."""
    parts = (holder or "").split()
    if len(parts) != 2:
        return False
    unit, invocation = parts
    if system.unit_property(unit, "InvocationID") != invocation:
        return False
    # Deactivating too: a stopping start's processes may still have the clone
    # mounted.
    return system.unit_property(unit, "ActiveState") in ("active", "activating", "reloading", "deactivating")


def key_lock(config, key):
    return f"{config.state_dir}/locks/{key}"


def clone(config, system, caller, pin, wanted=None):
    require_sandbox(config, system, caller)
    if not PIN.fullmatch(pin):
        raise Refused(f"{pin!r} is not a Chromium pin")
    key = bound_key(config, system, caller)
    deadline = system.now() + config.handover
    while True:
        # The lock is let go between tries, so the holder's own later steps
        # are never kept waiting behind this one.
        with system.lock(key_lock(config, key)):
            try:
                return claim(config, system, caller, key, pin, wanted)
            except Busy:
                if system.now() >= deadline:
                    raise
        # A caller that is gone stops its wait: else a job could leave
        # requests polling here after it ended, holding the socket's few
        # connections from the next job's `bind`.
        if not live(system, f"{caller.unit} {caller.invocation}"):
            raise Refused(f"{caller.unit} ended while waiting for its clone")
        system.sleep(2)


def claim(config, system, caller, key, pin, wanted):
    lease = lease_path(config, key)
    holder = system.read(lease)
    me = f"{caller.unit} {caller.invocation}"
    if holder is not None and holder.strip() != me and live(system, holder):
        raise Busy(f"{key}'s clone is in use by {holder.split()[0]}")
    if holder is not None and holder.strip() == me:
        # A second step of the same job: already mounted where it belongs.
        mounted = system.read(f"{lease}.target")
        if mounted:
            return mounted.strip()
    # Claimed BEFORE the clone, the mount and the chown -- minutes, for a
    # first clone -- so a second job of this pull request is refused rather
    # than mounting the same clone beside it.  A failure below leaves the
    # claim with this start, which is what a retry from the same job wants;
    # it lapses when the start ends.
    system.remove(f"{lease}.target")
    system.write(lease, me + "\n")

    dataset = f"{config.sandbox_dataset}/{key}"
    existing = system.zfs(
        "list", "-H", "-o", "name,domicile:slot,domicile:chowned,origin", "-r", "-d", "1", config.sandbox_dataset,
    )
    slot, chowned, was = None, False, None
    for line in existing.splitlines():
        name, value, done, source = (line.split("\t") + ["", "", ""])[:4]
        if name == dataset:
            slot, chowned, was = value, done == "yes", source
    if slot is not None and wanted is not None and was != wanted:
        # A run's key outlives its attempts: a re-run of the whole run builds
        # and snapshots afresh, and asks for exactly that snapshot.  The old
        # clone is this run's alone and its claim is now this start's.
        system.zfs("destroy", dataset)
        slot, chowned = None, False
    fresh = slot is None
    if fresh:
        snapshots = tree_snapshots(config, system)
        if wanted is not None:
            chosen = [s for s in snapshots if s[0] == wanted]
            if not chosen:
                raise Refused(f"{wanted!r} is not a snapshot of a tree")
        else:
            chosen = [s for s in snapshots if s[2] == pin] or snapshots
        if not chosen:
            raise Refused("no tree has been snapshotted yet; a trusted build makes the first")
        origin, slot = chosen[-1][0], chosen[-1][1]
        room = make_room(config, system, key)
        if room == "coming":
            # What was destroyed is still being freed: the caller tries again,
            # outside this lock, until its deadline.
            raise Busy(f"{config.sandbox_dataset} is freeing the clones destroyed for room")
        if room == "none":
            free = available(config, system)
            raise Refused(
                f"{config.sandbox_dataset} has {free // GIB}G free and a sandbox build may need "
                f"{config.min_free // GIB}G; not starting one it may not finish"
            )
        system.zfs("clone", "-o", "mountpoint=legacy", "-o", f"domicile:slot={slot}", origin, dataset)
    if not SLOT.fullmatch(slot or ""):
        raise Refused(f"{dataset} names no tree slot")
    system.zfs("set", f"domicile:last-used={int(system.now())}", dataset)

    # Mounted in the RUNNER UNIT'S mount namespace, over the trusted tree's own
    # path, and nowhere else.  `gn gen` writes absolute paths, so a tree has to
    # be built where it was built; inside this one unit, /build/trees/<slot> is
    # now the clone, and the trusted tree under it is out of reach.  The unit's
    # main process rather than the peer: the peer is the job's, and could sit
    # in a namespace of its own making.
    main = system.unit_property(caller.unit, "MainPID")
    if not DIGITS.fullmatch(main):
        raise Refused(f"{caller.unit} has no main process")
    target = f"{config.trees_root}/{slot}"
    with system.namespace(main) as namespace:
        # Opened, then checked: if the unit is still the same start with the
        # same main process, the namespace held open is that start's.
        if (
            system.unit_property(caller.unit, "InvocationID") != caller.invocation
            or system.unit_property(caller.unit, "MainPID") != main
        ):
            raise Refused(f"{caller.unit} ended while its clone was being mounted")
        # A retry from the same job after a failure below finds the clone
        # mounted already; mounting it again would stack a second mount.
        # findmnt lists every mount stacked there, lowest first, and only the
        # top one is what the path reaches.
        try:
            mounted = system.run_in(namespace, "findmnt", "-n", "-o", "SOURCE", "--mountpoint", target)
        except Refused:  # findmnt exits 1 when nothing is mounted there
            mounted = ""
        if mounted.split()[-1:] != [dataset]:
            system.run_in(namespace, "mount", "-t", "zfs", "-o", "nosuid,nodev", dataset, target)
        if not chowned:
            # Until it has finished once, not only on the clone's first use: a
            # chown that failed partway would otherwise leave the tree half the
            # trusted user's for good.  `--from` makes a rerun touch only what
            # is left.
            uid, gid = system.uid(config.sandbox_user)
            trusted_uid, _ = system.uid(config.trusted_user)
            # -h and -P: root changing owners never follows a link.
            system.run_in(
                namespace, "chown", "-h", "-R", "-P", f"--from={trusted_uid}", f"{uid}:{gid}", target,
            )
            system.zfs("set", "domicile:chowned=yes", dataset)
    system.write(f"{lease}.target", target + "\n")
    return target


def available(config, system):
    return int(system.zfs("get", "-H", "-p", "-o", "value", "available", config.sandbox_dataset).strip())


def freeing(config, system, free):
    """Bytes ZFS is still freeing in the background that will raise `free`:
    the pool's, unless the sandbox dataset's quota is what limits it."""
    quota, used = (
        int(v) if v.isdigit() else 0
        for v in system.zfs("get", "-H", "-p", "-o", "value", "quota,used", config.sandbox_dataset).split()
    )
    if quota and quota - used <= free:
        return 0
    pool = config.sandbox_dataset.partition("/")[0]
    out = system.run("zpool", "get", "-H", "-p", "-o", "value", "freeing", pool).strip()
    return int(out) if out.isdigit() else 0


def make_room(config, system, key):
    """Free room for a new clone by destroying the least recently used clones
    no job holds, oldest first, until a build fits.  Returns whether the room
    is there, is coming (blocks still being freed), or is not.

    A clone is only its pull request's or run's build cache: the next job of
    one destroyed here clones afresh and builds cold.  Without this, the open
    pull requests that built once hold their clones until they close or sit
    idle a week, and a new build is refused while the room sits in caches no
    job is using.

    Never touched: a clone whose lease is live, whose lock another request
    holds, or that a job used within `evict_after` -- a run's engine job mounts
    the clone its build job left, and fails if it is gone, so a clone stays
    for as long as a build and the wait for the next runner can take.
    Nothing here sleeps: the caller holds its own clone's lock, and ZFS frees
    a destroyed clone's blocks in the background, so waiting for them is the
    caller's to do between tries.
    """
    free = available(config, system)
    if free >= config.min_free:
        return "room"
    now = system.now()
    out = system.zfs(
        "list", "-H", "-p", "-o", "name,creation,domicile:last-used,used", "-r", "-d", "1", config.sandbox_dataset,
    )
    candidates = []
    for line in out.splitlines():
        name, created, last_used, used = (line.split("\t") + ["", "", ""])[:4]
        other = name.rpartition("/")[2]
        if name == config.sandbox_dataset or other == key or not re.fullmatch(r"(pr|run)-[0-9]+", other):
            continue
        last = int(last_used) if last_used.isdigit() else int(created)
        if now - last < config.evict_after:
            continue
        candidates.append((last, other, name, int(used) if used.isdigit() else 0))
    pending = freeing(config, system, free)
    for _, other, name, used in sorted(candidates):
        if free + pending >= config.min_free:
            break
        with system.try_lock(key_lock(config, other)) as mine:
            if not mine or live(system, system.read(lease_path(config, other))):
                continue
            try:
                system.zfs("destroy", name)
            except Refused as error:  # a busy clone is no reason to stop looking
                print(f"left {other}: {error}", file=sys.stderr)
                continue
            system.remove(lease_path(config, other))
            system.remove(f"{lease_path(config, other)}.target")
            print(f"destroyed {other}'s idle clone for room", file=sys.stderr)
            pending += used
        free = available(config, system)
    if free >= config.min_free:
        return "room"
    if free + pending >= config.min_free:
        return "coming"
    return "none"


# --- clearing up ------------------------------------------------------------------


def stale_clone(config, system, now, name, key, created, used):
    last = int(used) if used.isdigit() else int(created)
    if now - last > config.idle_days * 86400:
        return True
    if key.startswith("run-"):
        return now - int(created) > config.run_days * 86400
    try:
        return system.pull_request_state(config.repository, key[3:]) != "open"
    except Exception as error:  # the network is a reason to wait, not to fail
        print(f"left {key}: could not ask GitHub ({error})", file=sys.stderr)
        return False


def gc(config, system, caller):
    if caller.uid != 0:
        raise Refused("only root clears clones")
    now = system.now()
    out = system.zfs(
        "list", "-H", "-p", "-o", "name,creation,domicile:last-used,origin", "-r", "-d", "1", config.sandbox_dataset,
    )
    kept = kept_snapshots(config, system)
    removed = []
    for line in out.splitlines():
        name, created, used, origin = (line.split("\t") + ["", "", ""])[:4]
        key = name.rpartition("/")[2]
        if name == config.sandbox_dataset or not re.fullmatch(r"(pr|run)-[0-9]+", key):
            continue
        with system.lock(key_lock(config, key)):
            if live(system, system.read(lease_path(config, key))):
                continue
            # A clone of a snapshot no longer among its tree's newest is
            # destroyed even while its pull request is busy: it keeps that
            # snapshot -- and every block the tree has rewritten since -- held
            # against the trusted trees' quota.  The next job clones afresh.
            superseded = origin not in kept
            if not superseded and not stale_clone(config, system, now, name, key, created, used):
                continue
            try:
                system.zfs("destroy", name)
            except Refused as error:  # one busy clone is no reason to stop the sweep
                print(f"left {key}: {error}", file=sys.stderr)
                continue
            system.remove(lease_path(config, key))
            system.remove(f"{lease_path(config, key)}.target")
            removed.append(key)
    prune(config, system)
    return " ".join(removed) or "nothing"


VERBS = {
    "snapshot": (snapshot, 1, 1),
    "bind": (bind, 4, 4),
    "clone": (clone, 1, 2),
    "gc": (gc, 0, 0),
}


def handle(config, system, caller, line):
    words = line.split()
    if not words or words[0] not in VERBS:
        raise Refused(f"unknown request; one of {', '.join(sorted(VERBS))}")
    verb, low, high = VERBS[words[0]]
    args = words[1:]
    if not low <= len(args) <= high:
        raise Refused(f"{words[0]} takes {low}..{high} arguments")
    return verb(config, system, caller, *args)


def serve():
    config = Config(os.environ)
    system = System()
    connection = socket.socket(fileno=0)
    # A caller that connects and says nothing would otherwise hold one of the
    # socket's few connections for good.
    connection.settimeout(10)
    uid, pid = None, None
    try:
        creds = connection.getsockopt(socket.SOL_SOCKET, socket.SO_PEERCRED, struct.calcsize("3i"))
        pid, uid, _ = struct.unpack("3i", creds)
        # The peer as a process, not a number: its pid could be reused by
        # another unit's process between here and reading its cgroup.  Still
        # alive after the read means the cgroup read was its own.
        pidfd = connection.getsockopt(socket.SOL_SOCKET, SO_PEERPIDFD)
        line = connection.makefile("r").readline(4096)
        caller = caller_of(system, uid, pid)
        signal.pidfd_send_signal(pidfd, 0)
        os.close(pidfd)
        print(f"{caller.unit or 'root'} (uid {uid}) asks: {line.strip()}", file=sys.stderr)
        reply = "ok " + handle(config, system, caller, line)
    except Refused as error:
        reply = f"error {error}"
    except Exception as error:  # noqa: BLE001 -- the caller is owed an answer
        reply = f"error the helper failed: {type(error).__name__}: {error}"
    print(reply, file=sys.stderr)
    try:
        connection.sendall((reply + "\n").encode())
    except OSError:
        pass  # the caller left while it waited; nobody to answer
    connection.close()


def ask():
    """The client: `domicile-sandbox <request...>`; prints the answer, fails on an error."""
    path = os.environ.get("DOMICILE_SANDBOX_SOCKET", "/run/domicile-sandbox.sock")
    with socket.socket(socket.AF_UNIX, socket.SOCK_STREAM) as connection:
        connection.connect(path)
        connection.sendall((" ".join(sys.argv[2:]) + "\n").encode())
        reply = connection.makefile("r").read().strip()
    status, _, value = reply.partition(" ")
    if status != "ok":
        print(f"domicile-sandbox: {value or reply}", file=sys.stderr)
        sys.exit(1)
    print(value)


if __name__ == "__main__":
    if len(sys.argv) > 1 and sys.argv[1] == "ask":
        ask()
    elif len(sys.argv) > 1 and sys.argv[1] == "gc":
        print(gc(Config(os.environ), System(), Caller(0, None, None)))
    else:
        serve()
