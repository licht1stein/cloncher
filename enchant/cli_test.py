"""Exercise the launcher process boundary without opening a desktop session."""

import json
import os
from pathlib import Path
import re
import subprocess
import tempfile


ROOT = Path(__file__).resolve().parents[1]
LAUNCHER = ROOT / "bin/cloncher-ec"


def run(argv, *, stdin="", expected=0, **extra):
    p = subprocess.run(
        argv,
        env={**env, **extra},
        input=stdin,
        text=True,
        capture_output=True,
        timeout=15,
        cwd=work,
    )
    assert p.returncode == expected, (argv, p.returncode, p.stderr)
    return p.stdout


def worker(*args, replies, expected=0):
    text = run(
        ["ec", "run", "-I", ROOT / "enchant", ROOT / "enchant/main.ec", *args],
        stdin="".join(json.dumps(r) + "\n" for r in replies),
        expected=expected,
        CLONCHER_WINDOW="1",
    )
    return [json.loads(line) for line in text.splitlines()]


with tempfile.TemporaryDirectory() as tmp:
    work = Path(tmp)
    config = work / "config.edn"
    helper = work / "stub"
    helper.write_text('#!/bin/sh\nprintf "%s\\n" "$@"\n')
    helper.chmod(0o700)
    env = dict(
        os.environ,
        CLONCHER_CONFIG=str(config),
        CLONCHER_ROOT=str(ROOT),
        CLONCHER_COMPAT=str(helper),
        CLONCHER_PICK=str(helper),
        CLONCHER_ROWS=str(work / "rows"),
        XDG_CACHE_HOME=tmp,
        XDG_RUNTIME_DIR=tmp,
    )

    # These paths should return before loading config or starting Enchant.
    for mode in ("dmenu", "secret"):
        assert run([LAUNCHER, mode, "--prompt", "two words"]) == f"two words\n{mode}\n"
        run([LAUNCHER, mode, "--bad"], expected=2)
    for args in (
        ["keys"],
        ["clipboard-capture"],
        ["project-add", "a b"],
        ["projects", "add", "a b"],
    ):
        assert run([LAUNCHER, *args]).splitlines() == args
    assert not config.exists()

    # A probe failure cannot shift a later result into another command's slot.
    batch = [["printf", "%s", "a\nb"], ["false"], ["printf", "%s", "β"]]
    out = run(
        ["/usr/bin/python3", "-S", ROOT / "enchant/host/probes.py", json.dumps(batch)]
    )
    assert json.loads(out) == ["a\nb", "", "β"]

    # Simulate the GTK note dialog. A failed write must return the entire
    # original draft and allow cancellation without modifying the destination.
    note = work / "note with spaces.org"
    config.write_text(
        "{:menus {:main {:items []}} :scratchpad " + json.dumps(str(note)) + "}"
    )
    draft = "one\n$(false) and 'two'"
    note.mkdir()
    initial, retry = worker("note", replies=[draft, None])
    assert initial == ["note", "", ""] and retry[:2] == ["note", draft] and retry[2]
    note.rmdir()
    note.write_text("before")
    assert worker("note", replies=[draft]) == [initial]
    saved = note.read_text()
    assert re.fullmatch(r"before\n\* \[[^\n]+\]\n" + re.escape(draft) + "\n", saved)
    worker("note", replies=[None])
    assert note.read_text() == saved

    config.write_text("""{:menus {:main {:prompt "Fixture" :items [
      {:label "Fail" :action {:exec ["false"]}}
      {:label "Retry" :action {:exec ["true"]}}
    ]} :clipboard {:items []} :mail-codes {:items []}}}""")
    for menu in ("clipboard", "mail-codes"):
        assert worker("menu", menu, replies=[True]) == [["hide"]]
    root, rejected, hide, failed, again = worker(
        replies=[[0, "", "wrong type"], [0, "", False], True, [1, "", False], True]
    )
    assert rejected[13] == "Invalid picker response"
    assert hide == again == ["hide"]
    assert failed[3] == root[3] and failed[13] == "false exited 1"
    assert worker(replies=[None], expected=1) == [root]
    run([LAUNCHER, "menu", "absent"], expected=2)

print(
    "CLI: private modes, compatibility, probes, note persistence, retries and cancellation passed"
)
