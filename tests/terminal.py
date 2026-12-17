"""Drive the real TUI, isolated Git fixtures and an encrypted Kairos register."""

import fcntl
import os
from pathlib import Path
import pty
import select
import shutil
import struct
import subprocess
import tempfile
import termios
import time


APP = Path(__file__).resolve().parents[1] / "bin/mnemo"


def interact(env, commands):
    master, slave = pty.openpty()
    fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack("HHHH", 25, 122, 0, 0))
    attrs = termios.tcgetattr(slave)
    proc = subprocess.Popen([APP], env=env, stdin=slave, stdout=slave, stderr=slave)
    try:
        for keys, expected in commands:
            if isinstance(keys, int):
                fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack("HHHH", 25, keys, 0, 0))
            elif keys:
                os.write(master, keys)
            output = b""
            deadline = time.monotonic() + 12
            while expected not in output:
                if not select.select([master], [], [], 0.25)[0]:
                    assert proc.poll() is None and time.monotonic() < deadline, (expected, output[-800:])
                    continue
                output += os.read(master, 65536)
        os.write(master, b"q")
        assert proc.wait(timeout=6) == 0
        assert termios.tcgetattr(slave) == attrs
    finally:
        if proc.poll() is None:
            proc.kill()
            proc.wait()
        os.close(slave)
        os.close(master)


def check_tracking(root, env):
    """Remote-only changes must not be reported until an explicit Git fetch."""
    checkout = root / "fixture"
    other = root / "outside" / "other"
    other.parent.mkdir()

    def git(repo, *args):
        return subprocess.check_output(
            ["git", "-C", repo, "-c", "user.name=Test", "-c", "user.email=test@example.invalid",
             "-c", "commit.gpgsign=false", *args], text=True).strip()

    git(checkout, "commit", "--allow-empty", "-qm", "Initial")
    git(root, "clone", "-q", checkout, other)
    git(checkout, "remote", "add", "origin", other)
    git(checkout, "fetch", "-q", "origin")
    git(checkout, "branch", "--set-upstream-to=origin/main")
    git(other, "commit", "--allow-empty", "-qm", "Remote only")
    initial = git(checkout, "rev-parse", "HEAD")
    interact(env, [(b"", b"MNEMOSYNE"), (b"j", b"> fixture"), (b"\n", b"Git      Clean")])
    assert git(checkout, "rev-parse", "origin/main") == initial
    git(checkout, "fetch", "-q", "origin")
    interact(env, [(b"", b"MNEMOSYNE"), (b"j", b"> fixture"), (b"\n", b"Git      Behind 1")])
    assert git(checkout, "rev-parse", "HEAD") == initial
    git(checkout, "commit", "--allow-empty", "-qm", "Local only")
    (checkout / "local.txt").write_text("Pending work")
    interact(env, [(b"", b"MNEMOSYNE"), (b"j", b"> fixture"),
                   (b"\n", b"Edit + Diverged +1 -1")])
    assert (checkout / "local.txt").read_text() == "Pending work"
    print("PASS: cached refs, explicit fetch, behind, divergence and untouched local edits")


def check_github(root, env):
    tools = root / "tools"
    tools.mkdir()
    fake = tools / "gh"
    shutil.copyfile(Path(__file__).with_name("fixture-gh.py"), fake)
    fake.chmod(0o700)
    env = dict(env, PATH=str(tools) + os.pathsep + env["PATH"])
    checkout = root / "fixture"
    subprocess.run(["git", "-C", checkout, "remote", "set-url", "origin",
                    "https://github.com/example/remote-name.git"], check=True)
    subprocess.run(["git", "-C", checkout, "remote", "add", "upstream",
                    "git@github.com:other/upstream.git"], check=True)
    cmd = [APP, "sync", "--discussions", "fixture"]
    sync = subprocess.check_output(cmd, env=env, text=True)
    assert "2 remotes checked" in sync and "Behind 3" in sync, sync
    interact(env, [
        (b"", b"MNEMOSYNE"),
        (b"5", b"Handle resize"),
        (b"6", b"Improve layout"),
        (b"/example/remote-name\n", b"1 matches"),
        (b"p", b"Priority:"),
        (b"1\n", b"Priority updated locally"),
        (b"t", b"Task title"),
        (b"Reply to review\n", b"Priority:"),
        (b"0\n", b"Saved to fixture"),
        (b"\n", b"example/remote-name#8"),
    ])
    failed = subprocess.run(cmd, env=dict(env, FAIL_REVIEW="1"), capture_output=True, text=True)
    assert failed.returncode and "2 failed" in failed.stdout, failed
    interact(env, [(b"", b"MNEMOSYNE"), (b"7", b"Failed"), (b"6", b"Improve layout"),
                   (b"\n", b"Priority P1"), (b"j", b"Reply to review"), (b"j", b"Please revise"),
                   (b"j", b"Inline detail"), (b"jjjjj", b"Final message")])
    print("PASS: paged issues and PRs, origin vs upstream, comparison, review history, linked follow-ups and failure recovery")


def integration(root):
    key = root / "key"
    key.write_bytes(os.urandom(32))
    env = dict(os.environ, MNEMOSYNE_DB=str(root / "register.log"), MNEMOSYNE_ROOT=str(root),
               MNEMOSYNE_KEY_FILE=str(key), NO_COLOR="1")
    subprocess.run(["git", "init", "-q", "-b", "main", root / "fixture"], check=True)
    (root / "lisp").mkdir()
    (root / "lisp/alias").symlink_to(root / "fixture")

    def run(*args):
        return subprocess.check_output([APP, *args], env=env, text=True)

    first = run("scan")
    assert "1 checkout, 2 projects, 0 notes" in first and first == run("scan"), first
    interact(env, [
        (b"", b"MNEMOSYNE"),
        (b"j", b"2/2"),
        (48, b"> fixture"),
        (192, b"SELECTED   /   Enter to expand"),
        (b"n", b"Note title"),
        (b"Review\n", b"Source:"),
        (b"IRC\n", b"Ctrl-S Save"),
        (b"\x1b[200~q\n  pasted text\x1b[201~\x13", b"Saved to fixture"),
        (b"\n", b"pasted text"),
        (b"t", b"Task title"),
        (b"Check commit\n", b"Priority:"),
        (b"0\n", b"Saved to fixture"),
        (b"s", b"2 Waiting"),
        (b"2\n", b"Task updated"),
        (b"B", b"Encrypted backup:"),
        (os.fsencode(root) + b"\n", b"Verified:"),
    ])
    interact(env, [(b"", b"MNEMOSYNE"), (b"3", b"Waiting"), (b"4\n", b"pasted text")])
    archive, = root.glob("*.kdb")
    assert "Verified Mnemosyne backup" in run("verify", archive)
    assert b"pasted text" not in archive.read_bytes()
    copy = root / "restored register"
    run("restore", archive, copy)
    assert subprocess.run([APP, "restore", archive, copy], env=env, capture_output=True).returncode != 0
    interact(dict(env, MNEMOSYNE_DB=str(copy / "register.log")),
             [(b"", b"MNEMOSYNE"), (b"3", b"Waiting"), (b"4\n", b"pasted text")])
    broken = root / "broken.kdb"
    broken.write_bytes(archive.read_bytes()[:-1])
    assert subprocess.run([APP, "verify", broken], env=env, capture_output=True).returncode != 0
    print("PASS: discovery, reopen, multiline paste, tasks, terminal restore, encrypted backup and corruption rejection")
    check_tracking(root, env)
    check_github(root, env)


if __name__ == "__main__":
    with tempfile.TemporaryDirectory() as temp:
        integration(Path(temp))
