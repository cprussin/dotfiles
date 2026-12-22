"""Drives domicile-sandbox-helper.py's decisions against a fake machine.

    python3 test-domicile-sandbox-helper.py [path/to/domicile-sandbox-helper.py]

No zpool, no systemd and no root: `Fake` stands in for `System` and keeps the
datasets, snapshots, units and files the helper asks about in dictionaries.
"""

import contextlib
import importlib.util
import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
spec = importlib.util.spec_from_file_location(
    "helper", sys.argv.pop(1) if len(sys.argv) > 1 else os.path.join(HERE, "domicile-sandbox-helper.py")
)
helper = importlib.util.module_from_spec(spec)
spec.loader.exec_module(helper)

PIN_A = "a" * 40
PIN_B = "b" * 40
POOL = "tank-fast/chromium"
SANDBOX = "tank-fast/domicile-sandbox"
INV = {
    "github-runner-domicile.service": "1" * 32,
    "github-runner-domicile-pr.service": "2" * 32,
    "github-runner-domicile-pr-two.service": "3" * 32,
}

CONFIG = helper.Config(
    {
        "TREES_DATASET": POOL,
        "SANDBOX_DATASET": SANDBOX,
        "TREES_ROOT": "/build/trees",
        "TRUSTED_USER": "person",
        "SANDBOX_USER": "sandbox",
        "TRUSTED_UNITS": "github-runner-domicile.service github-runner-domicile-two.service",
        "SANDBOX_UNITS": "github-runner-domicile-pr.service github-runner-domicile-pr-two.service",
        "STATE_DIR": "/run/domicile-sandbox",
        "REPOSITORY": "cprussin/domicile",
    }
)


class Fake:
    def __init__(self):
        self.datasets = {POOL: {}, f"{POOL}/tree-0": {}, f"{POOL}/tree-1": {}, SANDBOX: {}}
        self.snapshots = []  # [name, pin]
        self.files = {}
        self.units = {unit: {"InvocationID": inv, "ActiveState": "active", "MainPID": "4242"} for unit, inv in INV.items()}
        self.ran = []
        self.clock = 1_800_000_000
        self.free = 300 * helper.GIB
        self.prs = {}
        self.locked = []
        self.links = set()
        self.mounted = ""
        self.fail_chown = False
        self.on_sleep = []
        self.held = set()
        self.busy_locks = set()
        self.freed_later = 0

    # System
    def run(self, *argv):
        self.ran.append(argv)
        if argv[0] == "zpool":
            return f"{getattr(self, 'pending_free', 0)}\n"
        if self.fail_chown and "chown" in argv:
            raise helper.Refused("chown failed")
        return ""

    def zfs(self, *args):
        self.ran.append(("zfs",) + args)
        verb = args[0]
        if verb == "list" and "snapshot" in args:
            rows = []
            for name, pin in self.snapshots:
                clones = ",".join(d for d, p in self.datasets.items() if p.get("origin") == name)
                rows.append(f"{name}\t{pin or '-'}\t{clones}")
            return "\n".join(rows) + "\n"
        if verb == "list" and args[-1] == SANDBOX:
            rows = []
            for name, props in self.datasets.items():
                if name == SANDBOX or name.startswith(SANDBOX + "/"):
                    if any("creation" in a and a.endswith(",used") for a in args):
                        rows.append(
                            f"{name}\t{props.get('creation', 0)}\t{props.get('domicile:last-used', '-')}\t{props.get('size', 0)}"
                        )
                    elif any("creation" in a for a in args):
                        rows.append(
                            f"{name}\t{props.get('creation', 0)}\t{props.get('domicile:last-used', '-')}\t{props.get('origin', '-')}"
                        )
                    else:
                        rows.append(
                            f"{name}\t{props.get('domicile:slot', '-')}\t{props.get('domicile:chowned', '-')}\t{props.get('origin', '-')}"
                        )
            return "\n".join(rows) + "\n"
        if verb == "list":
            name = args[-1]
            if name not in self.datasets:
                raise helper.Refused(f"zfs list: {name} does not exist")
            return name + "\n"
        if verb == "snapshot":
            name = args[-1]
            pin = None
            for option in args[1:-1]:
                if option.startswith("domicile:pin="):
                    pin = option.split("=", 1)[1]
            self.snapshots.append([name, pin])
            return ""
        if verb == "destroy":
            name = args[-1]
            if "@" in name:
                assert not any(p.get("origin") == name for p in self.datasets.values()), "destroyed a cloned snapshot"
                self.snapshots = [s for s in self.snapshots if s[0] != name]
            else:
                size = self.datasets.pop(name).get("size", 0)
                # ZFS frees a destroyed clone's blocks in the background.
                self.free += size - self.freed_later
                self.pending_free = getattr(self, "pending_free", 0) + self.freed_later
            return ""
        if verb == "get" and "quota,used" in args:
            quota = getattr(self, "quota", 0)
            return f"{quota}\n{quota - getattr(self, 'quota_room', self.free) if quota else 0}\n"
        if verb == "get":
            return f"{self.free}\n"
        if verb == "clone":
            props = {"origin": args[-2], "creation": self.clock}
            for i, word in enumerate(args):
                if word == "-o":
                    key, _, value = args[i + 1].partition("=")
                    props[key] = value
            self.datasets[args[-1]] = props
            return ""
        if verb == "set":
            key, _, value = args[1].partition("=")
            self.datasets[args[2]][key] = value
            return ""
        raise AssertionError(f"unexpected zfs {args}")

    def read(self, path):
        return self.files.get(path)

    def read_owned(self, path, uid):
        assert uid == 1000
        if path in self.links:
            raise helper.Refused(f"{path} is not a plain file")
        return self.files.get(path)

    def write(self, path, text):
        self.files[path] = text

    def remove(self, path):
        self.files.pop(path, None)

    @contextlib.contextmanager
    def namespace(self, pid):
        yield f"ns-{pid}"

    def run_in(self, namespace, *argv):
        out = self.run("nsenter", namespace, "--", *argv)
        return self.mounted if "findmnt" in argv else out

    @contextlib.contextmanager
    def lock(self, path):
        self.locked.append(path)
        self.held.add(path)
        try:
            yield
        finally:
            self.held.discard(path)

    @contextlib.contextmanager
    def try_lock(self, path):
        if path in self.busy_locks or path in self.held:
            yield False
            return
        with self.lock(path):
            yield True

    def unit_property(self, unit, name):
        return self.units.get(unit, {}).get(name, "")

    def uid(self, user):
        return {"person": (1000, 100), "sandbox": (990, 990)}[user]

    def now(self):
        return self.clock

    def sleep(self, seconds):
        assert not self.held, "slept holding a lock"
        self.clock += seconds
        step = getattr(self, "pending_free", 0) // getattr(self, "free_steps", 1) or getattr(self, "pending_free", 0)
        self.free += step
        self.pending_free = getattr(self, "pending_free", 0) - step
        for hook in self.on_sleep:
            hook()

    def pull_request_state(self, repository, number):
        return self.prs.get(number, "open")


def trusted():
    return helper.Caller(1000, "github-runner-domicile.service", INV["github-runner-domicile.service"])


def sandbox(unit="github-runner-domicile-pr.service"):
    return helper.Caller(990, unit, INV[unit])


def tree(fake, slot, pin):
    fake.files[f"/build/trees/{slot}/.domicile-synced-pin"] = pin + "\n"


class Snapshots(unittest.TestCase):
    def test_a_trusted_runner_snapshots_a_tree_with_its_pin(self):
        fake = Fake()
        tree(fake, "tree-0", PIN_A)
        name = helper.snapshot(CONFIG, fake, trusted(), "tree-0")
        self.assertEqual(fake.snapshots, [[name, PIN_A]])
        self.assertTrue(name.startswith(f"{POOL}/tree-0@ci-"))

    def test_a_stamp_that_is_a_link_is_refused(self):
        fake = Fake()
        tree(fake, "tree-0", PIN_A)
        fake.links.add("/build/trees/tree-0/.domicile-series-stamp")
        with self.assertRaises(helper.Refused):
            helper.snapshot(CONFIG, fake, trusted(), "tree-0")
        self.assertEqual(fake.snapshots, [])

    def test_a_sandbox_runner_cannot_snapshot(self):
        with self.assertRaises(helper.Refused):
            helper.snapshot(CONFIG, Fake(), sandbox(), "tree-0")

    def test_a_trusted_unit_running_as_another_user_cannot(self):
        caller = helper.Caller(990, "github-runner-domicile.service", INV["github-runner-domicile.service"])
        with self.assertRaises(helper.Refused):
            helper.snapshot(CONFIG, Fake(), caller, "tree-0")

    def test_only_a_slot_name(self):
        for slot in ["tree-0/../x", "../tree-0", "tree-", "tree-0@x"]:
            with self.assertRaises(helper.Refused):
                helper.snapshot(CONFIG, Fake(), trusted(), slot)

    def test_a_bad_pin_stamp_is_left_out(self):
        fake = Fake()
        fake.files["/build/trees/tree-0/.domicile-synced-pin"] = "x; rm -rf /\n"
        helper.snapshot(CONFIG, fake, trusted(), "tree-0")
        self.assertEqual(fake.snapshots[0][1], None)

    def test_old_snapshots_go_unless_a_clone_stands_on_them(self):
        fake = Fake()
        tree(fake, "tree-0", PIN_A)
        first = helper.snapshot(CONFIG, fake, trusted(), "tree-0")
        fake.datasets[f"{SANDBOX}/pr-1"] = {"origin": first}
        for _ in range(4):
            fake.clock += 60
            helper.snapshot(CONFIG, fake, trusted(), "tree-0")
        names = [name for name, _ in fake.snapshots]
        self.assertIn(first, names)
        self.assertEqual(len(names), 1 + CONFIG.keep)


class Binding(unittest.TestCase):
    def test_a_pull_request_job_binds_to_its_pull_request(self):
        fake = Fake()
        self.assertEqual(helper.bind(CONFIG, fake, sandbox(), "cprussin/domicile", "pull_request", "12", "99"), "pr-12")

    def test_other_events_bind_to_their_run(self):
        fake = Fake()
        self.assertEqual(helper.bind(CONFIG, fake, sandbox(), "cprussin/domicile", "push", "0", "99"), "run-99")

    def test_a_job_cannot_bind_twice(self):
        fake = Fake()
        helper.bind(CONFIG, fake, sandbox(), "cprussin/domicile", "pull_request", "12", "99")
        with self.assertRaises(helper.Refused):
            helper.bind(CONFIG, fake, sandbox(), "cprussin/domicile", "pull_request", "13", "99")

    def test_the_next_start_binds_afresh(self):
        fake = Fake()
        helper.bind(CONFIG, fake, sandbox(), "cprussin/domicile", "pull_request", "12", "99")
        INV_NEXT = "4" * 32
        fake.units["github-runner-domicile-pr.service"]["InvocationID"] = INV_NEXT
        caller = helper.Caller(990, "github-runner-domicile-pr.service", INV_NEXT)
        self.assertEqual(helper.bind(CONFIG, fake, caller, "cprussin/domicile", "pull_request", "13", "100"), "pr-13")

    def test_a_trusted_runner_cannot_bind(self):
        with self.assertRaises(helper.Refused):
            helper.bind(CONFIG, Fake(), trusted(), "cprussin/domicile", "push", "0", "1")

    def test_another_repository_or_bad_numbers(self):
        for args in [
            ("someone/else", "pull_request", "1", "1"),
            ("cprussin/domicile", "pull_request", "1/../2", "1"),
            ("cprussin/domicile", "pull_request", "1", "x"),
            ("cprussin/domicile", "pull_request", "01", "1"),
        ]:
            with self.assertRaises(helper.Refused):
                helper.bind(CONFIG, Fake(), sandbox(), *args)


class Cloning(unittest.TestCase):
    def setUp(self):
        self.fake = Fake()
        tree(self.fake, "tree-0", PIN_A)
        self.a = helper.snapshot(CONFIG, self.fake, trusted(), "tree-0")
        self.fake.clock += 60
        tree(self.fake, "tree-1", PIN_B)
        self.b = helper.snapshot(CONFIG, self.fake, trusted(), "tree-1")
        helper.bind(CONFIG, self.fake, sandbox(), "cprussin/domicile", "pull_request", "12", "99")

    def mounts(self):
        return [argv for argv in self.fake.ran if "mount" in argv]

    def test_an_unbound_job_gets_nothing(self):
        with self.assertRaises(helper.Refused):
            helper.clone(CONFIG, self.fake, sandbox("github-runner-domicile-pr-two.service"), PIN_A)

    def test_a_clone_comes_from_a_tree_at_its_pin_and_lands_at_that_trees_path(self):
        target = helper.clone(CONFIG, self.fake, sandbox(), PIN_A)
        self.assertEqual(target, "/build/trees/tree-0")
        self.assertEqual(self.fake.datasets[f"{SANDBOX}/pr-12"]["origin"], self.a)
        (mount,) = self.mounts()
        self.assertEqual(mount[:3], ("nsenter", "ns-4242", "--"))
        self.assertEqual(mount[-2:], (f"{SANDBOX}/pr-12", "/build/trees/tree-0"))
        chown = [argv for argv in self.fake.ran if "chown" in argv]
        self.assertEqual(len(chown), 1)
        self.assertIn("-h", chown[0])
        self.assertIn("--from=1000", chown[0])

    def test_no_tree_at_the_pin_takes_the_newest(self):
        target = helper.clone(CONFIG, self.fake, sandbox(), "c" * 40)
        self.assertEqual(target, "/build/trees/tree-1")

    def test_a_named_snapshot_must_be_a_trees(self):
        self.assertEqual(helper.clone(CONFIG, self.fake, sandbox(), PIN_B, self.a), "/build/trees/tree-0")
        fake = Fake()
        helper.bind(CONFIG, fake, sandbox(), "cprussin/domicile", "push", "0", "5")
        with self.assertRaises(helper.Refused):
            helper.clone(CONFIG, fake, sandbox(), PIN_A, "tank/home@x")

    def test_a_re_run_asking_for_another_snapshot_gets_a_fresh_clone_of_it(self):
        fake = Fake()
        tree(fake, "tree-0", PIN_A)
        first = helper.snapshot(CONFIG, fake, trusted(), "tree-0")
        helper.bind(CONFIG, fake, sandbox(), "cprussin/domicile", "push", "0", "5")
        self.assertEqual(helper.clone(CONFIG, fake, sandbox(), PIN_A, first), "/build/trees/tree-0")
        # The whole run again: same run id, a new start, a new build and snapshot.
        fake.clock += 60
        tree(fake, "tree-1", PIN_A)
        second = helper.snapshot(CONFIG, fake, trusted(), "tree-1")
        nxt = "6" * 32
        fake.units["github-runner-domicile-pr.service"]["InvocationID"] = nxt
        caller = helper.Caller(990, "github-runner-domicile-pr.service", nxt)
        helper.bind(CONFIG, fake, caller, "cprussin/domicile", "push", "0", "5")
        fake.ran.clear()
        self.assertEqual(helper.clone(CONFIG, fake, caller, PIN_A, second), "/build/trees/tree-1")
        self.assertEqual(fake.datasets[f"{SANDBOX}/run-5"]["origin"], second)
        self.assertIn(("zfs", "destroy", f"{SANDBOX}/run-5"), fake.ran)

    def test_the_same_snapshot_again_reuses_the_clone(self):
        fake = Fake()
        tree(fake, "tree-0", PIN_A)
        first = helper.snapshot(CONFIG, fake, trusted(), "tree-0")
        helper.bind(CONFIG, fake, sandbox(), "cprussin/domicile", "push", "0", "5")
        helper.clone(CONFIG, fake, sandbox(), PIN_A, first)
        nxt = "6" * 32
        fake.units["github-runner-domicile-pr.service"]["InvocationID"] = nxt
        caller = helper.Caller(990, "github-runner-domicile-pr.service", nxt)
        helper.bind(CONFIG, fake, caller, "cprussin/domicile", "push", "0", "5")
        fake.ran.clear()
        self.assertEqual(helper.clone(CONFIG, fake, caller, PIN_A, first), "/build/trees/tree-0")
        self.assertFalse([argv for argv in fake.ran if argv[:2] in (("zfs", "clone"), ("zfs", "destroy"))])

    def test_the_next_job_of_the_pull_request_reuses_its_clone_without_a_chown(self):
        helper.clone(CONFIG, self.fake, sandbox(), PIN_A)
        self.fake.ran.clear()
        nxt = "5" * 32
        self.fake.units["github-runner-domicile-pr.service"]["InvocationID"] = nxt
        caller = helper.Caller(990, "github-runner-domicile-pr.service", nxt)
        helper.bind(CONFIG, self.fake, caller, "cprussin/domicile", "pull_request", "12", "100")
        self.assertEqual(helper.clone(CONFIG, self.fake, caller, PIN_B), "/build/trees/tree-0")
        self.assertFalse([argv for argv in self.fake.ran if "chown" in argv])
        self.assertFalse([argv for argv in self.fake.ran if argv[:2] == ("zfs", "clone")])

    def test_a_clone_in_use_by_another_live_job_is_refused(self):
        helper.clone(CONFIG, self.fake, sandbox(), PIN_A)
        other = sandbox("github-runner-domicile-pr-two.service")
        helper.bind(CONFIG, self.fake, other, "cprussin/domicile", "pull_request", "12", "101")
        with self.assertRaises(helper.Refused):
            helper.clone(CONFIG, self.fake, other, PIN_A)
        self.fake.units["github-runner-domicile-pr.service"]["ActiveState"] = "inactive"
        self.assertEqual(helper.clone(CONFIG, self.fake, other, PIN_A), "/build/trees/tree-0")

    def test_a_job_waits_for_the_last_job_s_runner_to_stop(self):
        # The engine job is queued as the build job ends, and can land on the
        # other runner while the build's runner is still stopping.
        helper.clone(CONFIG, self.fake, sandbox(), PIN_A)
        other = sandbox("github-runner-domicile-pr-two.service")
        helper.bind(CONFIG, self.fake, other, "cprussin/domicile", "pull_request", "12", "101")
        start = self.fake.clock
        builder = self.fake.units["github-runner-domicile-pr.service"]
        self.fake.on_sleep.append(lambda: builder.update(ActiveState="inactive") if self.fake.clock - start >= 6 else None)
        self.assertEqual(helper.clone(CONFIG, self.fake, other, PIN_A), "/build/trees/tree-0")
        self.assertEqual(self.fake.clock - start, 6)
        self.assertEqual(self.fake.files["/run/domicile-sandbox/leases/pr-12"].split()[0], other.unit)

    def test_a_job_that_keeps_running_is_waited_for_only_so_long(self):
        helper.clone(CONFIG, self.fake, sandbox(), PIN_A)
        other = sandbox("github-runner-domicile-pr-two.service")
        helper.bind(CONFIG, self.fake, other, "cprussin/domicile", "pull_request", "12", "101")
        start = self.fake.clock
        with self.assertRaisesRegex(helper.Refused, "in use by github-runner-domicile-pr.service"):
            helper.clone(CONFIG, self.fake, other, PIN_A)
        self.assertGreaterEqual(self.fake.clock - start, CONFIG.handover)
        self.assertLess(self.fake.clock - start, CONFIG.handover + 5)

    def test_the_lock_is_taken_afresh_for_each_try(self):
        helper.clone(CONFIG, self.fake, sandbox(), PIN_A)
        other = sandbox("github-runner-domicile-pr-two.service")
        helper.bind(CONFIG, self.fake, other, "cprussin/domicile", "pull_request", "12", "101")
        self.fake.locked.clear()
        with self.assertRaises(helper.Refused):
            helper.clone(CONFIG, self.fake, other, PIN_A)
        self.assertGreater(len(self.fake.locked), 1)

    def test_a_waiter_whose_own_job_ended_stops_waiting(self):
        helper.clone(CONFIG, self.fake, sandbox(), PIN_A)
        other = sandbox("github-runner-domicile-pr-two.service")
        helper.bind(CONFIG, self.fake, other, "cprussin/domicile", "pull_request", "12", "101")
        self.fake.units[other.unit]["ActiveState"] = "inactive"
        start = self.fake.clock
        with self.assertRaisesRegex(helper.Refused, "ended while waiting"):
            helper.clone(CONFIG, self.fake, other, PIN_A)
        self.assertEqual(self.fake.clock, start)

    def test_the_clone_is_claimed_before_the_chown_finishes(self):
        # A first clone's chown takes minutes; a second job of the same pull
        # request asking meanwhile must be refused, not mounted beside it.
        self.fake.fail_chown = True
        with self.assertRaises(helper.Refused):
            helper.clone(CONFIG, self.fake, sandbox(), PIN_A)
        other = sandbox("github-runner-domicile-pr-two.service")
        helper.bind(CONFIG, self.fake, other, "cprussin/domicile", "pull_request", "12", "101")
        with self.assertRaises(helper.Refused):
            helper.clone(CONFIG, self.fake, other, PIN_A)

    def test_every_clone_and_every_gc_holds_the_pull_requests_lock(self):
        helper.clone(CONFIG, self.fake, sandbox(), PIN_A)
        self.assertEqual(self.fake.locked, ["/run/domicile-sandbox/locks/pr-12"])

    def test_a_chown_that_failed_is_finished_by_the_next_clone(self):
        self.fake.fail_chown = True
        with self.assertRaises(helper.Refused):
            helper.clone(CONFIG, self.fake, sandbox(), PIN_A)
        self.assertNotEqual(self.fake.datasets[f"{SANDBOX}/pr-12"].get("domicile:chowned"), "yes")
        self.fake.fail_chown = False
        self.fake.ran.clear()
        self.assertEqual(helper.clone(CONFIG, self.fake, sandbox(), PIN_A), "/build/trees/tree-0")
        self.assertTrue([argv for argv in self.fake.ran if "chown" in argv])
        self.assertEqual(self.fake.datasets[f"{SANDBOX}/pr-12"]["domicile:chowned"], "yes")

    def test_a_unit_that_restarted_meanwhile_gets_no_mount(self):
        real = self.fake.namespace

        @contextlib.contextmanager
        def restarted(pid):
            with real(pid) as namespace:
                self.fake.units["github-runner-domicile-pr.service"]["InvocationID"] = "6" * 32
                yield namespace

        self.fake.namespace = restarted
        with self.assertRaises(helper.Refused):
            helper.clone(CONFIG, self.fake, sandbox(), PIN_A)
        self.assertEqual(self.mounts(), [])

    def test_a_retry_after_a_failed_chown_does_not_mount_again(self):
        self.fake.fail_chown = True
        with self.assertRaises(helper.Refused):
            helper.clone(CONFIG, self.fake, sandbox(), PIN_A)
        self.fake.fail_chown = False
        self.fake.mounted = f"{SANDBOX}/pr-12\n"
        self.assertEqual(helper.clone(CONFIG, self.fake, sandbox(), PIN_A), "/build/trees/tree-0")
        self.assertEqual(len([m for m in self.mounts() if "findmnt" not in m]), 1)

    def test_a_clone_buried_under_another_mount_is_mounted_again_on_top(self):
        self.fake.mounted = f"{POOL}/tree-0\n{SANDBOX}/pr-12\nelsewhere\n"
        helper.clone(CONFIG, self.fake, sandbox(), PIN_A)
        self.assertEqual(len(self.mounts()), 1)

    def test_a_second_step_of_the_same_job_does_not_mount_again(self):
        helper.clone(CONFIG, self.fake, sandbox(), PIN_A)
        helper.clone(CONFIG, self.fake, sandbox(), PIN_A)
        self.assertEqual(len(self.mounts()), 1)

    def test_too_little_room_is_refused_before_cloning(self):
        self.fake.free = 10 * helper.GIB
        with self.assertRaises(helper.Refused):
            helper.clone(CONFIG, self.fake, sandbox(), PIN_A)
        self.assertNotIn(f"{SANDBOX}/pr-12", self.fake.datasets)

    HOURS = 3600

    def idle(self, key, hours_ago, size, origin=None):
        last = self.fake.clock - hours_ago * self.HOURS
        self.fake.datasets[f"{SANDBOX}/{key}"] = {
            "origin": origin or self.a, "creation": last, "domicile:last-used": str(last), "size": size,
        }

    def test_too_little_room_destroys_the_least_recently_used_idle_clone(self):
        self.fake.free = 60 * helper.GIB
        self.idle("pr-1", 30, 50 * helper.GIB)
        self.idle("pr-2", 20, 50 * helper.GIB)
        self.assertEqual(helper.clone(CONFIG, self.fake, sandbox(), PIN_A), "/build/trees/tree-0")
        self.assertNotIn(f"{SANDBOX}/pr-1", self.fake.datasets)
        self.assertIn(f"{SANDBOX}/pr-2", self.fake.datasets)
        self.assertIn(f"{SANDBOX}/pr-12", self.fake.datasets)

    def test_it_goes_on_to_the_next_oldest_until_a_build_fits(self):
        self.fake.free = 10 * helper.GIB
        self.idle("pr-1", 40, 50 * helper.GIB)
        self.idle("run-5", 30, 50 * helper.GIB)
        self.idle("pr-3", 20, 50 * helper.GIB)
        helper.clone(CONFIG, self.fake, sandbox(), PIN_A)
        self.assertNotIn(f"{SANDBOX}/pr-1", self.fake.datasets)
        self.assertNotIn(f"{SANDBOX}/run-5", self.fake.datasets)
        self.assertIn(f"{SANDBOX}/pr-3", self.fake.datasets)

    def test_a_clone_used_within_the_grace_period_survives_even_with_its_job_gone(self):
        # A run's engine job mounts the clone its build job left; the build's
        # start has ended, so the lease is not live, but the clone is needed.
        self.fake.free = 60 * helper.GIB
        self.idle("pr-1", 2, 50 * helper.GIB)
        self.fake.files["/run/domicile-sandbox/leases/pr-1"] = "github-runner-domicile-pr-two.service 0\n"
        with self.assertRaises(helper.Refused):
            helper.clone(CONFIG, self.fake, sandbox(), PIN_A)
        self.assertIn(f"{SANDBOX}/pr-1", self.fake.datasets)

    def test_a_clone_a_live_job_holds_is_never_destroyed_and_when_all_are_held_it_is_refused(self):
        self.fake.free = 60 * helper.GIB
        self.idle("pr-1", 30, 50 * helper.GIB)
        self.idle("pr-2", 20, 50 * helper.GIB)
        holder = f"github-runner-domicile-pr-two.service {INV['github-runner-domicile-pr-two.service']}\n"
        self.fake.files["/run/domicile-sandbox/leases/pr-1"] = holder
        self.fake.files["/run/domicile-sandbox/leases/pr-2"] = holder
        with self.assertRaises(helper.Refused) as raised:
            helper.clone(CONFIG, self.fake, sandbox(), PIN_A)
        self.assertNotIsInstance(raised.exception, helper.Busy)
        self.assertIn(f"{SANDBOX}/pr-1", self.fake.datasets)
        self.assertIn(f"{SANDBOX}/pr-2", self.fake.datasets)
        self.assertNotIn(f"{SANDBOX}/pr-12", self.fake.datasets)

    def test_a_clone_whose_lock_another_request_holds_is_left(self):
        self.fake.free = 60 * helper.GIB
        self.idle("pr-1", 30, 50 * helper.GIB)
        self.idle("pr-2", 20, 50 * helper.GIB)
        self.fake.busy_locks.add("/run/domicile-sandbox/locks/pr-1")
        helper.clone(CONFIG, self.fake, sandbox(), PIN_A)
        self.assertIn(f"{SANDBOX}/pr-1", self.fake.datasets)
        self.assertNotIn(f"{SANDBOX}/pr-2", self.fake.datasets)

    def test_room_freed_in_the_background_destroys_only_what_is_needed_and_is_waited_for(self):
        self.fake.free = 60 * helper.GIB
        self.fake.freed_later = 50 * helper.GIB
        self.fake.free_steps = 3
        self.idle("pr-1", 30, 50 * helper.GIB)
        self.idle("pr-2", 20, 50 * helper.GIB)
        self.assertEqual(helper.clone(CONFIG, self.fake, sandbox(), PIN_A), "/build/trees/tree-0")
        self.assertNotIn(f"{SANDBOX}/pr-1", self.fake.datasets)
        self.assertIn(f"{SANDBOX}/pr-2", self.fake.datasets)

    def test_the_pool_freeing_others_blocks_is_no_room_while_the_quota_limits(self):
        # Blocks the pool frees elsewhere don't raise a quota-bound dataset's room.
        self.fake.free = 60 * helper.GIB
        self.fake.quota, self.fake.quota_room = 200 * helper.GIB, 60 * helper.GIB
        self.fake.pending_free = 500 * helper.GIB
        self.idle("pr-1", 30, 50 * helper.GIB)
        self.assertEqual(helper.make_room(CONFIG, self.fake, "pr-12"), "room")
        self.assertNotIn(f"{SANDBOX}/pr-1", self.fake.datasets)

    def test_not_enough_even_with_every_idle_clone_gone_is_refused(self):
        self.fake.free = 10 * helper.GIB
        self.idle("pr-1", 30, 20 * helper.GIB)
        with self.assertRaises(helper.Refused):
            helper.clone(CONFIG, self.fake, sandbox(), PIN_A)
        self.assertNotIn(f"{SANDBOX}/pr-12", self.fake.datasets)

    def test_room_enough_destroys_nothing(self):
        self.idle("pr-1", 30, 50 * helper.GIB)
        helper.clone(CONFIG, self.fake, sandbox(), PIN_A)
        self.assertIn(f"{SANDBOX}/pr-1", self.fake.datasets)

    def test_a_bad_pin(self):
        with self.assertRaises(helper.Refused):
            helper.clone(CONFIG, self.fake, sandbox(), "../x")


class Clearing(unittest.TestCase):
    def test_closed_pull_requests_and_old_runs_go_and_live_ones_stay(self):
        fake = Fake()
        tree(fake, "tree-0", PIN_A)
        origin = helper.snapshot(CONFIG, fake, trusted(), "tree-0")
        now = fake.clock
        fake.datasets[f"{SANDBOX}/pr-1"] = {"origin": origin, "creation": now}
        fake.datasets[f"{SANDBOX}/pr-2"] = {"origin": origin, "creation": now}
        fake.datasets[f"{SANDBOX}/pr-3"] = {"origin": origin, "creation": now}
        fake.datasets[f"{SANDBOX}/run-7"] = {"origin": origin, "creation": now - 2 * 86400}
        fake.datasets[f"{SANDBOX}/run-8"] = {"origin": origin, "creation": now}
        fake.prs = {"1": "closed", "3": "closed"}
        fake.files["/run/domicile-sandbox/leases/pr-3"] = f"github-runner-domicile-pr.service {INV['github-runner-domicile-pr.service']}\n"
        removed = helper.gc(CONFIG, fake, helper.Caller(0, None, None))
        self.assertEqual(sorted(removed.split()), ["pr-1", "run-7"])

    def test_a_clone_of_a_superseded_snapshot_goes_so_the_snapshot_can(self):
        fake = Fake()
        tree(fake, "tree-0", PIN_A)
        old = helper.snapshot(CONFIG, fake, trusted(), "tree-0")
        fake.datasets[f"{SANDBOX}/pr-1"] = {"origin": old, "creation": fake.clock}
        for _ in range(CONFIG.keep):
            fake.clock += 60
            helper.snapshot(CONFIG, fake, trusted(), "tree-0")
        fake.prs = {"1": "open"}
        self.assertEqual(helper.gc(CONFIG, fake, helper.Caller(0, None, None)), "pr-1")
        self.assertNotIn(old, [name for name, _ in fake.snapshots])

    def test_a_clone_that_will_not_go_does_not_stop_the_sweep(self):
        fake = Fake()
        tree(fake, "tree-0", PIN_A)
        origin = helper.snapshot(CONFIG, fake, trusted(), "tree-0")
        for n in ("1", "2"):
            fake.datasets[f"{SANDBOX}/pr-{n}"] = {"origin": origin, "creation": fake.clock}
        fake.prs = {"1": "closed", "2": "closed"}
        real = fake.zfs

        def busy(*args):
            if args[:2] == ("destroy", f"{SANDBOX}/pr-1"):
                raise helper.Refused("dataset is busy")
            return real(*args)

        fake.zfs = busy
        self.assertEqual(helper.gc(CONFIG, fake, helper.Caller(0, None, None)), "pr-2")

    def test_only_root(self):
        with self.assertRaises(helper.Refused):
            helper.gc(CONFIG, Fake(), trusted())


class Callers(unittest.TestCase):
    def test_the_unit_comes_from_the_cgroup(self):
        fake = Fake()
        fake.files["/proc/7/cgroup"] = "0::/system.slice/github-runner-domicile-pr.service\n"
        caller = helper.caller_of(fake, 990, 7)
        self.assertEqual(caller.unit, "github-runner-domicile-pr.service")
        self.assertEqual(caller.invocation, INV["github-runner-domicile-pr.service"])

    def test_anything_else_is_refused(self):
        fake = Fake()
        for cgroup in [
            "0::/user.slice/user-1000.slice/session-1.scope\n",
            "0::/system.slice/github-runner-domicile-pr.service/inner\n",
            "",
        ]:
            fake.files["/proc/7/cgroup"] = cgroup
            with self.assertRaises(helper.Refused):
                helper.caller_of(fake, 990, 7)

    def test_unknown_requests(self):
        for line in ["", "rm -rf /", "clone", "snapshot a b"]:
            with self.assertRaises(helper.Refused):
                helper.handle(CONFIG, Fake(), trusted(), line)


if __name__ == "__main__":
    unittest.main()
