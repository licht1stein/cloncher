"""Multiline note control. Enchant owns the destination and write/retry policy."""

from datetime import datetime
from gi.repository import Gtk, Pango


class Note(Gtk.Box):
    def __init__(self, cancel):
        super().__init__(
            orientation=Gtk.Orientation.VERTICAL, width_request=718, height_request=230
        )
        self.add_css_class("note")
        header = Gtk.Box(spacing=10, margin_start=17, margin_end=12, margin_top=14)
        header.append(
            Gtk.Image(
                icon_name="document-edit-symbolic",
                width_request=28,
                height_request=28,
                valign=Gtk.Align.CENTER,
                css_classes=["note-icon"],
            )
        )
        header.append(Gtk.Label(label="Scratchpad", css_classes=["note-title"]))
        clock = Gtk.Label(
            label=datetime.now().strftime("%a %d %b · %H:%M"), hexpand=True, xalign=0
        )
        clock.add_css_class("muted")
        header.append(clock)
        close = Gtk.Button(icon_name="window-close-symbolic", has_frame=False)
        close.connect("clicked", cancel)
        header.append(close)
        self.append(header)
        self.editor = Gtk.TextView(
            wrap_mode=Gtk.WrapMode.WORD_CHAR,
            monospace=True,
            top_margin=6,
            bottom_margin=6,
            left_margin=21,
            right_margin=21,
            pixels_below_lines=4,
        )
        self.append(
            Gtk.ScrolledWindow(
                child=self.editor, vexpand=True, hscrollbar_policy=Gtk.PolicyType.NEVER
            )
        )
        footer = Gtk.Box(spacing=5, height_request=39, css_classes=["note-footer"])
        self.counter = Gtk.Label(
            xalign=0, hexpand=True, ellipsize=Pango.EllipsizeMode.END
        )
        self.counter.add_css_class("muted")
        footer.append(self.counter)
        for key in ("Ctrl", "Enter"):
            footer.append(
                Gtk.Label(label=key, valign=Gtk.Align.CENTER, css_classes=["keycap"])
            )
        footer.append(Gtk.Label(label="save", margin_start=5, css_classes=["muted"]))
        self.append(footer)
        self.editor.get_buffer().connect("changed", self.count_words)

    def text(self):
        buf = self.editor.get_buffer()
        return buf.get_text(*buf.get_bounds(), False)

    def count_words(self, *args):
        n = len(self.text().split())
        self.counter.set_text(f"{n} word" if n == 1 else f"{n} words")

    def load(self, text, error):
        if self.text() != text:
            self.editor.get_buffer().set_text(text)
        self.count_words()
        if error:
            self.counter.set_text(error)
        self.editor.grab_focus()
