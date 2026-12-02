#!/usr/bin/env python3

# Unit test for removing the session directories of dead builds in
# redo/database/_setup.py. A session is removed once every build in it has
# ended, whether it finished, failed or was killed, in this or another
# activation's temporary directory. It is kept while a build, a stopped build
# or a forked child of one still has its lock, and when it has an empty
# .running file or none. The builds are real forked processes.
import os
import shutil
import signal
import sys
import tempfile

from database import _setup

root = tempfile.mkdtemp()
this_activation = os.path.join(root, "tmp.this.adamant")
other_activation = os.path.join(root, "tmp.other.adamant")
os.environ["ADAMANT_TMP_DIR"] = this_activation

release_r, release_w = os.pipe()
holders = []


def session(activation, name):
    path = os.path.join(activation, name)
    os.makedirs(os.path.join(path, "db"))
    return path


def start_holder(session_dir, target, fork_child=False):
    ready_r, ready_w = os.pipe()
    pid = os.fork()
    if pid == 0:
        os.close(release_w)
        os.close(ready_r)
        _setup._create_running_file(session_dir, target)
        if fork_child and os.fork() != 0:
            os._exit(0)
        os.write(ready_w, str(os.getpid()).encode())
        os.read(release_r, 1)
        os._exit(0)
    os.close(ready_w)
    holder = int(os.read(ready_r, 32))
    os.close(ready_r)
    if fork_child:
        os.waitpid(pid, 0)
    holders.append(holder)
    return holder


def kill(pid, reap=True):
    os.kill(pid, signal.SIGKILL)
    if reap:
        os.waitpid(pid, 0)
    else:
        os.waitid(os.P_PID, pid, os.WEXITED | os.WNOWAIT)


def make_cases():
    cases = []

    s = session(this_activation, "1")
    start_holder(s, "live")
    cases.append(("live build", s, True))

    s = session(this_activation, "2")
    kill(start_holder(s, "killed"))
    cases.append(("killed build", s, False))

    s = session(this_activation, "3")
    kill(start_holder(s, "unreaped"), reap=False)
    cases.append(("killed build not yet reaped", s, False))

    s = session(this_activation, "4")
    os.kill(start_holder(s, "stopped"), signal.SIGSTOP)
    cases.append(("stopped build", s, True))

    s = session(this_activation, "5")
    start_holder(s, "forked", fork_child=True)
    cases.append(("forked child of an ended build", s, True))

    s = session(this_activation, "6")
    start_holder(s, "a")
    kill(start_holder(s, "b"))
    cases.append(("one live and one killed build", s, True))

    s = session(this_activation, "7")
    open(os.path.join(s, "old" + _setup._RUNNING_SUFFIX), "w").close()
    cases.append(("empty .running file", s, True))

    s = session(this_activation, "8")
    cases.append(("no .running file", s, True))

    s = session(other_activation, "9")
    kill(start_holder(s, "other"))
    cases.append(("killed build of another activation", s, False))

    s = session(this_activation, "10")
    _setup._create_running_file(s, "self")
    cases.append(("build of the removing process", s, True))

    return cases


def run_cases():
    failures = 0
    try:
        cases = make_cases()
        _setup._remove_dead_sessions()
        for name, session_dir, kept in cases:
            if os.path.isdir(session_dir) != kept:
                failures += 1
                expected, actual = ("kept", "removed") if kept else ("removed", "kept")
                print("FAILED: " + name + " was " + actual + ", expected " + expected, file=sys.stderr)
    finally:
        for pid in holders:
            try:
                os.kill(pid, signal.SIGCONT)
                os.kill(pid, signal.SIGKILL)
                os.waitpid(pid, 0)
            except (ProcessLookupError, ChildProcessError):
                pass
        os.close(release_w)
        shutil.rmtree(root, ignore_errors=True)
    if failures:
        sys.exit(1)
    print("passed.", file=sys.stderr)


if __name__ == "__main__":
    run_cases()
