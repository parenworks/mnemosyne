"""Drive the real TUI, isolated Git fixtures and an encrypted Kairos register."""

import fcntl
import json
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
            if callable(keys):
                keys()
            elif isinstance(keys, int):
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
    (other / "patch.txt").write_text("Incoming text\n")
    git(other, "add", "patch.txt")
    git(other, "commit", "-qm", "Remote only")
    initial = git(checkout, "rev-parse", "HEAD")
    select_fixture = [(b"", b"MNEMOSYNE"), (b"j", b"> fixture")]
    interact(env, select_fixture + [(b"\n", b"Git      Clean"), (b"v", b"Already up to date"),
                                    (b"U", b"Press F"), (b"F", b"Fetch origin/main for fixture?"),
                                    (b"\n", b"Cancelled")])
    assert git(checkout, "rev-parse", "origin/main") == initial
    fetch = select_fixture + [(b"F", b"Fetch origin/main for fixture?"), (b"y\n", b"Fast-forward available"),
                              (b"jjjjj", b"+Incoming text")]
    interact(env, fetch + [(b"U", b"Type ff"), (b"\n", b"Cancelled")])
    assert git(checkout, "rev-parse", "origin/main") == git(other, "rev-parse", "HEAD")
    assert git(checkout, "rev-parse", "HEAD") == initial
    interact(env, fetch + [(b"U", b"Type ff"),
                           (lambda: (checkout / "new.txt").write_text("pending"), b""),
                           (b"ff\n", b"Update blocked")])
    assert (checkout / "new.txt").read_text() == "pending"
    (checkout / "new.txt").unlink()

    def move_upstream():
        git(other, "commit", "--allow-empty", "-qm", "Another commit")
        git(checkout, "fetch", "-q", "origin")

    interact(env, fetch + [(b"U", b"Type ff"), (move_upstream, b""),
                           (b"ff\n", b"changed since preview")])
    assert git(checkout, "rev-parse", "HEAD") == initial
    interact(env, fetch + [(b"U", b"Type ff"), (b"ff\n", b"Fast-forwarded to")])
    assert git(checkout, "rev-parse", "HEAD") == git(other, "rev-parse", "HEAD")
    assert (checkout / "patch.txt").read_text() == "Incoming text\n"
    git(other, "commit", "--allow-empty", "-qm", "Another remote change")
    git(checkout, "commit", "--allow-empty", "-qm", "Local only")
    interact(env, select_fixture + [(b"F", b"Fetch origin/main for fixture?"), (b"y\n", b"Not a fast-forward"),
                                    (b"U", b"Not a fast-forward")])
    assert git(checkout, "log", "-1", "--format=%s") == "Local only"
    (checkout / "local.txt").write_text("Pending work")
    interact(env, [(b"", b"MNEMOSYNE"), (b"j", b"> fixture"),
                   (b"\n", b"Edit + Diverged +1 -1")])
    assert (checkout / "local.txt").read_text() == "Pending work"
    print("PASS: cached diff, fetch, cancellation, stale refs, local edits, fast-forward and divergence")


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
    subprocess.run(cmd, env=dict(env, CHANGED="yes"), check=True, capture_output=True)
    interact(env, [
        (b"", b"MNEMOSYNE"),
        (b"8", b"Conflict"),
        (b"9\n", b"Release: v1 -> v2"),
        (b"j", b"#8 reviews: 1 -> 2"),
        (b"k", b"#1 comments: 1 -> 3"),
        (b"5", b"Handle resize"),
        (b"6", b"Improve layout"),
        (b"/example/remote-name\n", b"1 matches"),
        (b"p", b"Priority:"),
        (b"1\n", b"Priority updated locally"),
        (b"t", b"Task title"),
        (b"Reply to review\n", b"Priority:"),
        (b"0\n", b"Saved to fixture"),
        (b"\n", b"example/remote-name#8"),
        (b"[", b"READ ONLY"),
        (b"n", b"Read only."),
        (b"L", b"Live register"),
    ])
    failed = subprocess.run(cmd, env=dict(env, FAIL_REVIEW="1"), capture_output=True, text=True)
    assert failed.returncode and "2 failed" in failed.stdout, failed
    interact(env, [(b"", b"MNEMOSYNE"), (b"7", b"Failed"), (b"6", b"Improve layout"),
                   (b"\n", b"Priority P1"), (b"j", b"Reply to review"), (b"jj", b"Please revise"),
                   (b"jj", b"Inline detail"), (b"jjjjj", b"Final message")])
    print("PASS: paged issues and PRs, origin vs upstream, comparison, review history, linked follow-ups and failure recovery")


def check_automation(root, env):
    backups = root / "mounted destination"
    backups.mkdir()
    env = dict(env, MNEMOSYNE_DB=str(root / "plaintext.log"))
    env.pop("MNEMOSYNE_AGENT", None)
    env.pop("MNEMOSYNE_KEY_FILE")
    env.pop("MNEMOSYNE_BACKUP_KEY_FILE", None)

    def invoke(*args, fail=False, text=None):
        result = subprocess.run([APP, *args], env=env, capture_output=True, text=True, input=text)
        assert (result.returncode != 0) == fail, (args, result.stdout, result.stderr)
        return result.stdout

    invoke("scan")
    checkout = root / "fixture"
    payload = '{"summary":"Selected summary","project":"mnemosyne","source":"Not imported"}'
    for invalid in ('{}', '{"summary":" "}', '{"summary":false}', '[]', payload + '{}', '{'):
        invoke("agent-hook", checkout, text=invalid, fail=True)
    invoke("agent-hook", root, text=payload, fail=True)
    invoke("agent-hook", "fixture", text=payload, fail=True)
    assert "SKIPPED" in invoke("agent-hook", checkout, text='{"summary":null}')
    assert ", 0 notes at " in invoke("scan")
    assert "SAVED" in invoke("agent-hook", checkout, text=payload)
    assert "DUPLICATE" in invoke("capture", "fixture", text="Selected summary")
    assert ", 1 note at " in invoke("scan")
    assert b"Not imported" not in Path(env["MNEMOSYNE_DB"]).read_bytes()
    env["MNEMOSYNE_AGENT"] = "reviewer"
    assert "SAVED" in invoke("capture", "fixture", text="Manual summary")
    assert "DUPLICATE" in invoke("agent-hook", checkout, text='{"summary":"Manual summary"}')
    assert b"Agent: reviewer" in Path(env["MNEMOSYNE_DB"]).read_bytes()
    invoke("remember", "NAS", backups, fail=True)
    invoke("remember", "external", backups, "--local")
    invoke("backup-to", "external", fail=True)
    invoke("backup-encrypted", backups, fail=True)
    assert not list(backups.glob("*.kdb"))
    env["MNEMOSYNE_BACKUP_KEY_FILE"] = str(root / "key")
    invoke("backup-to", "external")
    archive, = backups.glob("*.kdb")
    assert b"Selected summary" not in archive.read_bytes()
    invoke("verify", archive)
    copy = root / "automation-copy"
    invoke("restore", archive, copy)
    assert "not yet verified" not in invoke("destinations")
    env.pop("MNEMOSYNE_BACKUP_KEY_FILE")
    invoke("verify", archive, fail=True)
    restored = dict(env, MNEMOSYNE_DB=str(copy / "register.log"), MNEMOSYNE_KEY_FILE=str(root / "key"))
    interact(restored, [(b"", b"MNEMOSYNE"), (b"4", b"Agent"), (b"/Selected summary\n", b"1 matches"),
                        (b"\n", b"Selected summary"), (b"M", b"external"),
                        (b"1jA", b"Decision title"), (b"Shared API\n", b"Ctrl-S Save"),
                        (b"Preserve API compatibility\x13", b"ADR 0001"),
                        (b"1jd", b"blocked by which project"), (b"mnemosyne\n", b"waiting for"),
                        (b"New API\n", b"fixture needs mnemosyne"), (b"x", b"Dependency resolved"),
                        (b"H", b"History: bN"), (b"b1\n", b"READ ONLY b1"),
                        (b"0", b"No matching entries"), (b"L", b"ADR 0001")])
    print("PASS: summary selection, duplicate hook, local mount checks, fail-closed encryption and restored data")


def check_scheduled_backups(root, env):
    target = root / "test share"
    target.mkdir()
    env = dict(env, MNEMOSYNE_DB=str(root / "daily.log"), MNEMOSYNE_DESTINATION="NAS",
               MNEMOSYNE_BACKUP_KEY_FILE=str(root / "key"))
    env.pop("MNEMOSYNE_KEY_FILE", None)
    # Do not deliver fixture notifications to the desktop.
    (root / "notify-send").symlink_to("/usr/bin/true")
    env["PATH"] = str(root) + os.pathsep + env["PATH"]
    local = root / "daily.log.backups"
    job = APP.with_name("mnemo-backup")
    subprocess.run([APP, "scan"], env=env, check=True)
    subprocess.run([APP, "remember", "NAS", target, "--local"], env=env, check=True)
    offline = target.rename(root / "offline")
    assert subprocess.run([job], env=env).returncode == 1
    first, = local.glob("*.kdb")
    assert not target.exists()
    assert subprocess.run([job, "--status"], env=env).returncode == 1
    offline.rename(target)
    subprocess.run([job], env=env, check=True)
    subprocess.run([job], env=env, check=True)
    subprocess.run([job, "--status"], env=env, check=True)
    remote, = target.glob("*.kdb")
    assert list(local.glob("*.kdb")) == [first]
    for file in (first, remote):
        subprocess.run([APP, "verify", file], env=env, check=True)
        assert subprocess.run([APP, "verify", file], env=dict(env, MNEMOSYNE_BACKUP_KEY_FILE=""),
                              capture_output=True).returncode != 0
    events = [json.loads(line) for line in (local / "history.jsonl").read_text().splitlines()]
    assert [e["state"] for e in events if e["target"] == "destination:NAS"] == [
        "started", "failed", "started", "verified"]
    print("PASS: offline destination, independent encrypted local archive, catch-up and deduplication")


def integration(root):
    key = root / "key"
    key.write_bytes(os.urandom(32))
    env = dict(os.environ, MNEMOSYNE_DB=str(root / "register.log"), MNEMOSYNE_ROOT=str(root),
               MNEMOSYNE_KEY_FILE=str(key), NO_COLOR="1")
    env.pop("MNEMOSYNE_BACKUP_KEY_FILE", None)
    check_scheduled_backups(root, env)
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
    check_automation(root, env)


if __name__ == "__main__":
    with tempfile.TemporaryDirectory() as temp:
        integration(Path(temp))
