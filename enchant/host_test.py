#!/usr/bin/python3 -B
"""Run with xvfb-run -a /usr/bin/python3 -B enchant/host_test.py."""

import base64
import io
import json
import os
from contextlib import redirect_stdout
from itertools import product
from pathlib import Path
import runpy
import sys
import tempfile
from types import SimpleNamespace
import unittest
from unittest.mock import patch
import warnings


def isolated_host(root):
    auth = Path(os.environ.get("XAUTHORITY", ""))
    if not auth.parent.name.startswith("xvfb-run.") or not auth.is_file():
        raise SystemExit(__doc__)
    display = os.environ["DISPLAY"]
    os.environ.clear()
    os.environ.update(
        HOME=str(root),
        LANG="C.UTF-8",
        XDG_RUNTIME_DIR=str(root),
        PATH=str(root / "tools"),
        DISPLAY=display,
        XAUTHORITY=str(auth),
        GDK_BACKEND="x11",
        GTK_A11Y="none",
        GSK_RENDERER="cairo",
        GDK_DISABLE="gl,vulkan",
        DBUS_SESSION_BUS_ADDRESS="disabled:",
        GSETTINGS_BACKEND="memory",
    )

    def forbid_commands(event, args):
        if event in {"subprocess.Popen", "os.system", "os.exec", "os.posix_spawn"}:
            raise AssertionError(f"Unexpected command: {event}")

    sys.addaudithook(forbid_commands)
    host = Path(__file__).resolve().parent / "host"
    sys.path.insert(0, str(host))
    return SimpleNamespace(**runpy.run_path(str(host / "pick")))


class Matching(unittest.TestCase):
    def test_prefix_free(self):
        # Sorted neighbors suffice: all descendants immediately follow a prefix.
        for fixed in product(("", "a", "A", "as", "asd", "s", "9"), repeat=3):
            codes = matching.shortcuts(12, fixed)
            self.check_codes(12, codes)
            if fixed[0]:
                self.assertEqual(fixed[0].lower(), codes[0])
        for count in (0, 1, 9, 10, 80, 81, 82, 730, 2000):
            self.check_codes(count, matching.shortcuts(count))
            if count >= 9:
                self.check_codes(count, matching.shortcuts(count, matching.HOME))

    def check_codes(self, count, codes):
        self.assertEqual(count, len(codes))
        ordered = sorted(codes)
        for code in codes:
            self.assertRegex(code, "^[a-z0-9]+$")
        for a, b in zip(ordered, ordered[1:]):
            self.assertFalse(b.startswith(a), (a, b))

    def test_single_word_matches_iff_subsequence(self):
        words = ["".join(w) for n in range(1, 6) for w in product("ab", repeat=n)]
        index = list(map(matching.prepare, words))
        for query in words:

            def matches(word):
                letters = iter(word)
                return all(c in letters for c in query)

            expected = [i for i, word in enumerate(words) if matches(word)]
            self.assertCountEqual(expected, matching.rank(index, query, [], []))

    def test_literals_initials_fixed_and_limit(self):
        index = list(map(matching.prepare, ["Straße", "Blue Sky", "x_y/z", "Blue Sky"]))
        for query, expected in (
            (" STRASSE ", [0]),
            ("bs", [1, 3]),
            ("sky blue", [1, 3]),
            ("x_y/z", [2]),
        ):
            self.assertEqual(expected, matching.rank(index, query, [], []))
        self.assertEqual([2, 1, 3], matching.rank(index, "bs", [], ["", "", "bs", ""]))
        self.assertEqual(
            list(range(80)), matching.rank(index[1:2] * 100, "blue", [], [])
        )


class Host(unittest.TestCase):
    def setUp(self):
        self.enterContext(warnings.catch_warnings())
        warnings.filterwarnings(
            "ignore", category=DeprecationWarning, module=r"gi\.events"
        )
        # Exceptions in GTK signal handlers otherwise only go to stderr.
        errors = []
        self.addCleanup(self.assertEqual, errors, [])
        self.enterContext(
            patch.object(sys, "excepthook", lambda t, e, tb: errors.append(e))
        )

    def picker(self, mode="session", rows=""):
        with patch.object(sys, "stdin", io.StringIO(rows)):
            p = host.Picker("Test", mode)
        self.addCleanup(p.window.destroy)
        if p.view is not None:
            self.addCleanup(p.preview.update, None)
        if p.session:
            p.worker = SimpleNamespace(stdin=io.BytesIO(), terminate=lambda: None)
            p.buffer = bytearray()
            self.addCleanup(lambda: p.pending and GLib.source_remove(p.pending))
        self.p = p
        return p

    def receive(self, *message):
        with tempfile.TemporaryFile(dir=root) as wire:
            wire.write(json.dumps(message).encode() + b"\n")
            wire.seek(0)
            self.assertTrue(self.p.receive(wire.fileno(), GLib.IO_IN))

    def replies(self):
        return [
            json.loads(line) for line in self.p.worker.stdin.getvalue().splitlines()
        ]

    def press(self, key, mods=0):
        return self.p.key_pressed(None, key, 0, mods)

    def dispatch(self):
        # Expedite the actual debounce source without sleeping.
        source = GLib.MainContext.default().find_source_by_id(self.p.pending)
        source.set_ready_time(0)
        for _ in range(100):
            GLib.MainContext.default().iteration(False)
            if not self.p.pending:
                return
        self.fail("query was not dispatched")

    def test_standalone_index_and_dmenu(self):
        for mode, query, mods, expected in (
            ("pick", "tail", 0, "90"),
            ("dmenu", "row", 0, "row tail"),
            ("dmenu", "custom", 0, "custom"),
            ("dmenu", "row", CTRL, "row"),
        ):
            p = self.picker(mode, "row\n" * 90 + "row tail\n")
            p.entry.set_text(query)
            if query == "row":
                self.assertEqual(91, len(p.matches))
                p.select(90)
            with redirect_stdout(io.StringIO()) as out:
                if not self.press(Gdk.KEY_Return, mods):
                    p.entry.emit("activate")
            self.assertEqual(expected + "\n", out.getvalue())
            self.assertEqual(0, p.status)

    def test_secret(self):
        for cancel in (True, False):
            with redirect_stdout(io.StringIO()) as out:
                p = self.picker("secret")
                self.assertIsInstance(p.entry, host.Gtk.PasswordEntry)
                self.assertFalse(p.entry.get_enable_undo())
                self.assertTrue(p.title.get_visible())
                self.assertIsNone(p.view)
                p.entry.set_text(" fake ; secret ")
                self.assertFalse(self.press(Gdk.KEY_semicolon))
                if cancel:
                    self.press(Gdk.KEY_Escape)
                else:
                    p.entry.emit("activate")
            self.assertEqual("" if cancel else " fake ; secret \n", out.getvalue())
            self.assertEqual(int(cancel), p.status)

    def test_source_index_after_filter(self):
        for action in ("click", "enter", "alternate"):
            p = self.picker()
            p.show_rows(
                "Menu",
                1,
                ["other", "late", "early"],
                ["", "find", "find"],
                query="find",
                selected=1,
                ranking=[[False, False, order, 0, None] for order in (0, 1, 0)],
            )
            self.assertEqual([2, 1], p.matches)
            self.assertEqual("late", p.rows.get_string(p.selection.get_selected()))
            if action == "click":
                p.view.emit("activate", 1)
            elif action == "enter":
                p.entry.emit("activate")
            else:
                self.press(Gdk.KEY_Return, CTRL)
            p.entry.emit("activate")  # busy: no duplicate
            self.assertEqual([[1, "find", action == "alternate"]], self.replies())

    def test_live_and_wifi_rows(self):
        p = self.picker()
        names = ["WiFi monitor", "WiFi settings", "Guest", "Home", "Other"]
        details = [["⚡", name, "", "open", "", 0, False] for name in names]
        ranking = [
            [i == 0, i == 0, 0, 0, network]
            for i, network in enumerate([None, None, "available", "connected", None])
        ]
        p.show_rows(
            "Menu",
            2,
            names,
            ["", "", "wifi", "wifi", ""],
            details=details,
            fixed=[""] * 5,
            ranking=ranking,
        )
        p.window.present()

        def rendered():
            rows = sorted(p._shortcuts, key=lambda item: item.get_position())
            return [
                (
                    r.name_label.get_text(),
                    r.rule.get_visible() and r.rule.has_css_class("divider"),
                    r.name_label.has_css_class("connected"),
                    r.glyph.has_css_class("emoji"),
                )
                for r in (item.get_child() for item in rows)
            ]

        self.assertEqual(["s", "a"], p.codes)
        self.assertEqual(
            [
                ("WiFi monitor", False, False, True),
                ("WiFi settings", True, False, True),
            ],
            rendered(),
        )
        p.entry.set_text("wifi")
        self.assertEqual(
            [
                ("Home", False, True, False),
                ("Guest", False, False, False),
                ("WiFi monitor", True, False, True),
                ("WiFi settings", True, False, True),
            ],
            rendered(),
        )
        p.entry.emit("activate")
        self.assertEqual([[3, "wifi", False]], self.replies())

    def test_quick_jump(self):
        p = self.picker()
        p.show_rows(
            "Menu", None, ["skip"] + [f"item {i}" for i in range(12)], query="item"
        )
        first, second = map(ord, p.codes[-1])
        self.press(first, Gdk.ModifierType.ALT_MASK)
        self.assertEqual(chr(first), p.jump)
        p.key_released(None, Gdk.KEY_Alt_L, 0, 0)
        self.assertIsNone(p.jump)
        self.press(Gdk.KEY_semicolon)
        self.press(first)
        self.press(Gdk.KEY_BackSpace)
        self.assertEqual("", p.jump)
        self.press(first)
        self.assertEqual([], self.replies())
        self.press(second)
        self.assertEqual([[12, "item", False]], self.replies())

    def test_enter_does_not_run_unseen_suggestion(self):
        for query in (">cmd", ">>cmd", ">>>cmd", "(+ 1 2)", "search"):
            p = self.picker()
            p.show_rows("Menu", 1, ["old"], mode="initial")
            p.entry.set_text(query)
            self.assertTrue(self.press(Gdk.KEY_Return))
            self.dispatch()
            self.assertTrue(self.press(Gdk.KEY_Return, CTRL))
            self.receive("pick", "Menu", 1, [query], [""], query)
            self.assertEqual(
                [
                    ["query", query, False, ["", 0]]
                    if query != "search"
                    else ["query", query, False, None]
                ],
                self.replies(),
            )

    def test_stale_calc_and_cancel(self):
        for cancel in (True, False):
            p = self.picker()
            p.show_rows("Menu", 1, ["old"])
            p.entry.set_text("=1")
            self.dispatch()
            self.press(Gdk.KEY_Return)
            p.entry.set_text("=12")
            self.receive(
                "pick",
                "Calc",
                None,
                ["1"],
                [],
                "=1",
                0,
                False,
                [],
                [],
                [],
                "expression",
            )
            self.assertEqual("=12", p.entry.get_text())
            self.assertEqual([], p.matches)
            self.assertEqual(1, len(self.replies()))
            self.press(Gdk.KEY_Return, CTRL)
            self.dispatch()
            if cancel:
                self.press(Gdk.KEY_Escape)
            self.receive(
                "pick",
                "Calc",
                None,
                ["12"],
                [],
                "=12",
                0,
                False,
                [],
                [],
                [],
                "expression",
            )
            self.assertEqual(["query", "query"], [r[0] for r in self.replies()[:2]])
            self.assertEqual([None if cancel else [0, "=12", True]], self.replies()[2:])

    def test_note_retry(self):
        p = self.picker()
        self.receive("note", "first", "")
        self.assertEqual("1 word", p.note.counter.get_text())
        text = "first\n第二  word\n"
        p.note.editor.get_buffer().set_text(text)
        self.assertEqual("3 words", p.note.counter.get_text())
        self.assertFalse(self.press(Gdk.KEY_Return))
        self.press(Gdk.KEY_Return, CTRL)
        self.receive("note", text, "Write failed")
        self.assertEqual(text, p.note.text())
        self.assertEqual("Write failed", p.note.counter.get_text())
        self.press(Gdk.KEY_Escape)
        self.assertEqual([text, None], self.replies())

    def test_preview(self):
        p = self.picker()
        text, binary, link, image = [root / n for n in ("script", "bin", "link", "png")]
        text.write_text("#!/bin/false\n" + "é" * 5000)
        text.chmod(0o700)
        binary.write_bytes(b"a\0b")
        link.symlink_to(text)
        # Recent GdkPixbuf uses a sandboxed image loader. Only allow its
        # sandbox launcher on PATH, never the user's commands.
        if Path("/usr/bin/bwrap").exists():
            (root / "tools").mkdir()
            (root / "tools/bwrap").symlink_to("/usr/bin/bwrap")

        image.write_bytes(
            base64.b64decode(
                "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mNk"
                "+A8AAQUBAScY42YAAAAASUVORK5CYII="
            )
        )
        p.show_rows(
            "Menu", None, ["other", "script"], previews=[str(binary), str(text)]
        )
        preview = p.preview
        old = preview.pending
        p.entry.set_text("script")
        self.assertIsNone(GLib.MainContext.default().find_source_by_id(old))
        for path, expected in (
            (text, text.read_text()[:4096]),
            (image, ""),
            (binary, GLib.format_size(3)),
            (link, "No preview"),
            (root, "No preview"),
            (root / "missing", "Preview unavailable"),
        ):
            if path != text:
                preview.update(str(path))
            self.assertEqual(path.name, preview.name.get_text())
            GLib.source_remove(preview.pending)
            self.assertFalse(preview.render())
            self.assertEqual(expected, preview.text.get_text())
            self.assertEqual(path == image, preview.image.get_visible())
        p.entry.set_text("absent")
        self.assertFalse(preview.box.get_visible())


if __name__ == "__main__":
    with tempfile.TemporaryDirectory() as directory:
        root = Path(directory)
        host = isolated_host(root)
        matching, Gdk, GLib = host.matching, host.Gdk, host.GLib
        CTRL = Gdk.ModifierType.CONTROL_MASK
        unittest.main()
