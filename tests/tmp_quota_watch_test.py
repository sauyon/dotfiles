#!/usr/bin/env python3
"""Unit tests for home/scripts/tmp-quota-watch."""

import ctypes
import importlib.machinery
import importlib.util
import io
import json
import os
import re
import subprocess
import sys
import tempfile
import unittest
from types import SimpleNamespace

# Never write __pycache__ (especially if run as root against Nix store paths).
sys.dont_write_bytecode = True


def load_module():
    repo_root = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
    script_path = os.path.join(repo_root, "home", "scripts", "tmp-quota-watch")
    loader = importlib.machinery.SourceFileLoader("tmp_quota_watch", script_path)
    spec = importlib.util.spec_from_loader("tmp_quota_watch", loader)
    assert spec is not None
    mod = importlib.util.module_from_spec(spec)
    loader.exec_module(mod)
    return mod, script_path


MOD, SCRIPT_PATH = load_module()


def fake_statvfs(
    *,
    f_frsize=4096,
    f_blocks=16_384_000,  # ~62.5 GiB
    f_bfree=16_000_000,
    f_files=1_048_576,
    f_ffree=1_040_000,
):
    return SimpleNamespace(
        f_bsize=f_frsize,
        f_frsize=f_frsize,
        f_blocks=f_blocks,
        f_bfree=f_bfree,
        f_bavail=f_bfree,
        f_files=f_files,
        f_ffree=f_ffree,
    )


class TestQuotactlParsing(unittest.TestCase):
    def test_qcmd_constant_matches_linux_abi(self):
        self.assertEqual(MOD.SYS_QUOTACTL_FD, 443)
        self.assertEqual(MOD.QCMD_GET_USRQUOTA, 0x80000700)

    def test_parse_dqblk_50gib_and_inodes(self):
        dq = MOD.IfDqblk()
        dq.dqb_bhardlimit = 50 * 1024 * 1024  # 50 GiB in 1024-byte blocks
        dq.dqb_curspace = 36 * 1024 * 1024 * 1024  # 36 GiB (72%)
        dq.dqb_ihardlimit = 1_000_000
        dq.dqb_curinodes = 12_345

        sample = MOD.parse_dqblk("/tmp", dq, fake_statvfs())
        self.assertEqual(sample.source, "quotactl_fd")
        self.assertEqual(sample.limit_bytes, 50 * 1024**3)
        self.assertEqual(sample.used_bytes, 36 * 1024**3)
        self.assertAlmostEqual(sample.bytes_pct, 72.0, places=3)
        self.assertEqual(sample.inodes_limit, 1_000_000)
        self.assertEqual(sample.inodes_used, 12_345)

    def test_parse_dqblk_falls_back_to_statvfs_when_ihardlimit_zero(self):
        dq = MOD.IfDqblk()
        dq.dqb_bhardlimit = 50 * 1024 * 1024
        dq.dqb_curspace = 1024 * 1024
        dq.dqb_ihardlimit = 0
        dq.dqb_isoftlimit = 0
        dq.dqb_curinodes = 500

        st = fake_statvfs(f_files=1_048_576, f_ffree=1_048_000)
        sample = MOD.parse_dqblk("/tmp", dq, st)
        self.assertEqual(sample.source, "quotactl_fd")
        self.assertEqual(sample.limit_bytes, 50 * 1024**3)
        self.assertEqual(sample.inodes_limit, 1_048_576)
        self.assertEqual(sample.inodes_used, 500)

    def test_query_mount_quota_uses_quotactl_fd_when_supported(self):
        seen_calls = []

        def fake_syscall(fd, cmd, uid, dq_ptr):
            seen_calls.append((fd, cmd, uid))
            dq = ctypes.cast(dq_ptr, ctypes.POINTER(MOD.IfDqblk)).contents
            dq.dqb_bhardlimit = 50 * 1024 * 1024
            dq.dqb_curspace = 5 * 1024**3
            dq.dqb_ihardlimit = 800_000
            dq.dqb_curinodes = 4_000
            return 0

        with tempfile.TemporaryDirectory() as tmp:
            sample = MOD.query_mount_quota(
                tmp, 1000, syscall_fn=fake_syscall, statvfs_fn=lambda _: fake_statvfs()
            )
        self.assertEqual(len(seen_calls), 1)
        self.assertEqual(seen_calls[0][1], MOD.QCMD_GET_USRQUOTA)
        self.assertEqual(seen_calls[0][2], 1000)
        self.assertEqual(sample.source, "quotactl_fd")
        self.assertEqual(sample.limit_bytes, 50 * 1024**3)
        self.assertEqual(sample.used_bytes, 5 * 1024**3)

    def test_query_mount_quota_falls_back_to_statvfs_on_enosys(self):
        def failing_syscall(fd, cmd, uid, dq_ptr):
            return -1

        st = fake_statvfs(
            f_frsize=4096,
            f_blocks=1000,
            f_bfree=250,
            f_files=5000,
            f_ffree=4000,
        )
        with tempfile.TemporaryDirectory() as tmp:
            sample = MOD.query_mount_quota(
                tmp, 1000, syscall_fn=failing_syscall, statvfs_fn=lambda _: st
            )
        self.assertEqual(sample.source, "statvfs")
        self.assertEqual(sample.limit_bytes, 1000 * 4096)
        self.assertEqual(sample.used_bytes, 750 * 4096)
        self.assertEqual(sample.inodes_limit, 5000)
        self.assertEqual(sample.inodes_used, 1000)


class TestHysteresis(unittest.TestCase):
    def test_bytes_hysteresis_transitions(self):
        self.assertEqual(MOD.next_state("OK", 69.9, 1.0), "OK")
        self.assertEqual(MOD.next_state("OK", 70.0, 1.0), "WARN")
        self.assertEqual(MOD.next_state("OK", 85.0, 1.0), "CRIT")

        # WARN holds between 60% and 84.9%, clears below 60%, escalates at 85%.
        self.assertEqual(MOD.next_state("WARN", 69.9, 1.0), "WARN")
        self.assertEqual(MOD.next_state("WARN", 60.0, 1.0), "WARN")
        self.assertEqual(MOD.next_state("WARN", 59.9, 1.0), "OK")
        self.assertEqual(MOD.next_state("WARN", 84.9, 1.0), "WARN")
        self.assertEqual(MOD.next_state("WARN", 85.0, 1.0), "CRIT")

        # CRIT holds down to 75%, downgrades to WARN in [60%, 75%), clears below 60%.
        self.assertEqual(MOD.next_state("CRIT", 84.9, 1.0), "CRIT")
        self.assertEqual(MOD.next_state("CRIT", 75.0, 1.0), "CRIT")
        self.assertEqual(MOD.next_state("CRIT", 74.9, 1.0), "WARN")
        self.assertEqual(MOD.next_state("CRIT", 60.0, 1.0), "WARN")
        self.assertEqual(MOD.next_state("CRIT", 59.9, 1.0), "OK")

    def test_inodes_drive_transitions_independently(self):
        self.assertEqual(MOD.next_state("OK", 5.0, 70.0), "WARN")
        self.assertEqual(MOD.next_state("WARN", 5.0, 65.0), "WARN")
        self.assertEqual(MOD.next_state("WARN", 5.0, 85.0), "CRIT")
        self.assertEqual(MOD.next_state("CRIT", 5.0, 59.9), "OK")

    def test_invalid_prev_state_defaults_to_ok(self):
        self.assertEqual(MOD.next_state("BOGUS", 50.0, 10.0), "OK")
        self.assertEqual(MOD.next_state("BOGUS", 72.0, 10.0), "WARN")


class TestEndToEndAndProm(unittest.TestCase):
    def test_run_once_transitions_prometheus_and_readonly_invariant(self):
        with tempfile.TemporaryDirectory() as root:
            runtime_dir = os.path.join(root, "run")
            fake_tmp = os.path.join(root, "tmp")
            fake_var_tmp = os.path.join(root, "var_tmp")
            fake_proc = os.path.join(root, "proc")
            os.makedirs(os.path.join(fake_tmp, "big-leak"))
            os.makedirs(os.path.join(fake_tmp, "active-worker"))
            os.makedirs(fake_var_tmp)
            os.makedirs(os.path.join(fake_proc, "12345", "fd"))

            leak_file = os.path.join(fake_tmp, "big-leak", "artifact.bin")
            active_file = os.path.join(fake_tmp, "active-worker", "sock.log")
            var_file = os.path.join(fake_var_tmp, "sandbox.dat")
            with open(leak_file, "wb") as fh:
                fh.write(b"x" * 65536)
            with open(active_file, "wb") as fh:
                fh.write(b"y" * 8192)
            with open(var_file, "wb") as fh:
                fh.write(b"z" * 16384)
            os.symlink(active_file, os.path.join(fake_proc, "12345", "fd", "3"))
            os.symlink(
                active_file + " (deleted)", os.path.join(fake_proc, "12345", "fd", "4")
            )

            quota_state = {"curspace": 10 * 1024**3, "curinodes": 1000}

            def fake_syscall(fd, cmd, uid, dq_ptr):
                dq = ctypes.cast(dq_ptr, ctypes.POINTER(MOD.IfDqblk)).contents
                dq.dqb_bhardlimit = 50 * 1024 * 1024  # 50 GiB
                dq.dqb_curspace = quota_state["curspace"]
                dq.dqb_ihardlimit = 1_000_000
                dq.dqb_curinodes = quota_state["curinodes"]
                return 0

            # 1. Initial OK -> OK: zero log output, writes .prom and state JSON.
            log1 = io.StringIO()
            MOD.run_once(
                runtime_dir=runtime_dir,
                tmp_path=fake_tmp,
                shm_path=None,
                var_tmp_path=fake_var_tmp,
                proc_root=fake_proc,
                syscall_fn=fake_syscall,
                statvfs_fn=lambda _: fake_statvfs(),
                log_stream=log1,
                use_syslog_prefix=True,
            )
            self.assertEqual(log1.getvalue(), "")

            prom_path = os.path.join(runtime_dir, "metrics", "tmp-quota.prom")
            state_path = os.path.join(runtime_dir, "tmp-quota-watch.json")
            self.assertTrue(os.path.isfile(prom_path))
            self.assertTrue(os.path.isfile(state_path))
            # Verify no leftover temp files in metrics/ or runtime_dir.
            self.assertEqual(os.listdir(os.path.join(runtime_dir, "metrics")), ["tmp-quota.prom"])

            with open(prom_path, "r", encoding="utf-8") as fh:
                prom_text = fh.read()
            for metric in (
                "fujiwara_tmp_usrquota_used_bytes",
                "fujiwara_tmp_usrquota_limit_bytes",
                "fujiwara_tmp_usrquota_inodes_used",
                "fujiwara_tmp_usrquota_inodes_limit",
                "fujiwara_var_tmp_used_bytes",
            ):
                self.assertIn(f"# TYPE {metric} gauge\n", prom_text)
                self.assertRegex(prom_text, rf"(?m)^{re.escape(metric)} \d+$")
            self.assertIn(f"fujiwara_tmp_usrquota_limit_bytes {50 * 1024**3}\n", prom_text)
            self.assertIn(f"fujiwara_tmp_usrquota_used_bytes {10 * 1024**3}\n", prom_text)
            self.assertIn("fujiwara_tmp_usrquota_source_quotactl 1\n", prom_text)

            # 2. Cross into WARN (72%): logs <4> with top entries and open_fds=0 vs 2.
            quota_state["curspace"] = 36 * 1024**3
            log2 = io.StringIO()
            MOD.run_once(
                runtime_dir=runtime_dir,
                tmp_path=fake_tmp,
                shm_path=None,
                var_tmp_path=fake_var_tmp,
                proc_root=fake_proc,
                syscall_fn=fake_syscall,
                statvfs_fn=lambda _: fake_statvfs(),
                log_stream=log2,
                use_syslog_prefix=True,
            )
            out2 = log2.getvalue()
            self.assertIn("<4>", out2)
            self.assertIn("transition=OK->WARN", out2)
            self.assertIn("big-leak", out2)
            self.assertIn("(open_fds=0)", out2)
            self.assertIn("active-worker", out2)
            self.assertIn("(open_fds=2)", out2)

            # 3. Stay in WARN at 65% (inside hysteresis band): zero log output.
            quota_state["curspace"] = int(32.5 * 1024**3)
            log3 = io.StringIO()
            MOD.run_once(
                runtime_dir=runtime_dir,
                tmp_path=fake_tmp,
                shm_path=None,
                var_tmp_path=fake_var_tmp,
                proc_root=fake_proc,
                syscall_fn=fake_syscall,
                statvfs_fn=lambda _: fake_statvfs(),
                log_stream=log3,
                use_syslog_prefix=True,
            )
            self.assertEqual(log3.getvalue(), "")

            # 4. Escalate to CRIT (88%): logs <3>.
            quota_state["curspace"] = 44 * 1024**3
            log4 = io.StringIO()
            MOD.run_once(
                runtime_dir=runtime_dir,
                tmp_path=fake_tmp,
                shm_path=None,
                var_tmp_path=fake_var_tmp,
                proc_root=fake_proc,
                syscall_fn=fake_syscall,
                statvfs_fn=lambda _: fake_statvfs(),
                log_stream=log4,
                use_syslog_prefix=True,
            )
            self.assertIn("<3>", log4.getvalue())
            self.assertIn("transition=WARN->CRIT", log4.getvalue())

            # 5. Clear below 60% (50%): logs <5> recovery.
            quota_state["curspace"] = 25 * 1024**3
            log5 = io.StringIO()
            MOD.run_once(
                runtime_dir=runtime_dir,
                tmp_path=fake_tmp,
                shm_path=None,
                var_tmp_path=fake_var_tmp,
                proc_root=fake_proc,
                syscall_fn=fake_syscall,
                statvfs_fn=lambda _: fake_statvfs(),
                log_stream=log5,
                use_syslog_prefix=True,
            )
            self.assertIn("<5>", log5.getvalue())
            self.assertIn("transition=CRIT->OK", log5.getvalue())

            # Read-only invariant: every fixture file still exists untouched.
            self.assertTrue(os.path.isfile(leak_file))
            self.assertTrue(os.path.isfile(active_file))
            self.assertTrue(os.path.isfile(var_file))

            # State JSON reflects final OK state.
            with open(state_path, "r", encoding="utf-8") as fh:
                saved = json.load(fh)
            self.assertEqual(saved["states"][fake_tmp], "OK")

    def test_dir_usage_deduplicates_hardlinks_and_bounds_entries(self):
        with tempfile.TemporaryDirectory() as root:
            a = os.path.join(root, "a.bin")
            b = os.path.join(root, "b.bin")
            with open(a, "wb") as fh:
                fh.write(b"a" * 32768)
            os.link(a, b)
            os.symlink(a, os.path.join(root, "sym.bin"))

            total, trunc = MOD.dir_usage_bytes(root)
            self.assertFalse(trunc)
            # Hardlink b should not double-count a.
            st_a = os.lstat(a)
            expected = st_a.st_blocks * 512 if st_a.st_blocks > 0 else st_a.st_size
            self.assertEqual(total, expected)

            _, trunc_small = MOD.dir_usage_bytes(root, max_entries=1)
            self.assertTrue(trunc_small)

    def test_built_binary_runs_with_empty_path(self):
        bin_path = os.environ.get("TMP_QUOTA_WATCH_BIN")
        if not bin_path:
            self.skipTest("TMP_QUOTA_WATCH_BIN not set")
        with tempfile.TemporaryDirectory() as root:
            run_dir = os.path.join(root, "run")
            fake_tmp = os.path.join(root, "tmp")
            fake_var = os.path.join(root, "var_tmp")
            os.makedirs(fake_tmp)
            os.makedirs(fake_var)
            proc = subprocess.run(
                [
                    bin_path,
                    "--runtime-dir",
                    run_dir,
                    "--tmp-path",
                    fake_tmp,
                    "--shm-path",
                    "",
                    "--var-tmp-path",
                    fake_var,
                    "--print-prom",
                ],
                env={"PATH": ""},
                capture_output=True,
                text=True,
                check=False,
            )
            self.assertEqual(proc.returncode, 0, msg=proc.stderr)
            self.assertIn("fujiwara_tmp_usrquota_used_bytes", proc.stdout)
            self.assertTrue(
                os.path.isfile(os.path.join(run_dir, "metrics", "tmp-quota.prom"))
            )


if __name__ == "__main__":
    unittest.main()
