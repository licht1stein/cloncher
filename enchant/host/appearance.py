"""GTK presentation for the Enchant picker. Install once, refresh after state changes."""

import os
from pathlib import Path
import re

from gi.repository import Gtk, Pango


def _palette():
    # Same Noctalia tokens and file as cloncher.palette. Only import hex colors.
    colors = dict(
        terminal_background="#0a1512",
        terminal_foreground="#dae5df",
        terminal_selection_bg="#344c42",
        terminal_selection_fg="#b4cbc2",
        terminal_bright_black="#80968e",
        surface_container_low="#1f2c27",
        outline_variant="#344c42",
        primary="#b9d65b",
        on_primary="#233600",
        on_surface_variant="#b4cbc2",
        error="#ffb4ab",
    )
    config = Path(os.getenv("XDG_CONFIG_HOME") or Path.home() / ".config")
    try:
        text = (config / "launcher/colors.css").read_text()
    except (OSError, UnicodeError):
        return colors
    for name, value in re.findall(
        r"(?m)^\s*@define-color\s+(\w+)\s+(#[\da-fA-F]{6})\s*;", text
    ):
        if name in colors:
            colors[name] = value
    return colors


_CSS = """
window.backdrop { background: transparent; box-shadow: none; }
.enchant {
    background: alpha(%(terminal_background)s, 0.87);
    border: 1px solid alpha(%(outline_variant)s, 0.67);
    border-radius: 12px;
    box-shadow: none;
    color: %(terminal_foreground)s;
    font: 13px "JetBrainsMono Nerd Font", "JetBrains Mono", monospace;
}
.enchant entry, .enchant passwordentry, .enchant entry text,
.enchant listview, .enchant row, .enchant scrolledwindow {
    background: transparent;
    border: none;
    outline: none;
    box-shadow: none;
    padding: 0;
    margin: 0;
    min-height: 0;
    color: %(terminal_foreground)s;
    caret-color: %(terminal_foreground)s;
}
.enchant .arrow { color: %(primary)s; font-size: 15px; }
.enchant .note textview, .enchant .note textview text {
    background: transparent;
    color: %(terminal_foreground)s;
    caret-color: %(primary)s;
    font-size: 17px;
}
.enchant .note button { color: %(terminal_foreground)s; }
.enchant.scratchpad { border-radius: 22px; }
.enchant .note-title { font: 500 15px sans-serif; }
.enchant .note-icon { background: %(primary)s; color: %(on_primary)s; border-radius: 8px; }
.enchant .note-footer {
    background: alpha(%(terminal_background)s, 0.47);
    border-radius: 0 0 21px 21px;
    padding: 0 14px 0 21px;
    font-size: 12px;
}
.enchant .keycap {
    font: 11px sans-serif;
    padding: 2px 4px;
    border: 1px solid %(outline_variant)s;
    border-radius: 5px;
    color: %(on_surface_variant)s;
}
.enchant .secret { color: %(on_surface_variant)s; padding-left: 13px; }
.enchant .glyph { color: %(primary)s; font-size: 16px; }
.enchant .connected { color: %(primary)s; font-weight: bold; }
.enchant .emoji { font-size: 26px; }
.enchant .cursor { padding: 0 8px; margin: 0 5px; border-radius: 5px; }
.enchant row:selected .cursor {
    background: %(terminal_selection_bg)s;
    color: %(terminal_selection_fg)s;
}
.enchant .shortcut { font-size: 10px; }
.enchant .muted, .enchant placeholder { color: %(terminal_bright_black)s; opacity: 1; }
.enchant .error { color: %(error)s; }
.enchant .divider { background: alpha(%(outline_variant)s, 0.67); min-height: 1px; margin: 6px 13px; }
.enchant .status {
    background: alpha(%(surface_container_low)s, 0.47);
    border-radius: 0 0 11px 11px;
}
.enchant .mode {
    background: %(primary)s;
    color: %(on_primary)s;
    padding: 0 10px;
    border-bottom-left-radius: 11px;
}
"""


def _line(text):
    return re.sub(r"[\r\n\t\x00]", " ", text or "")


def _label(**props):
    return Gtk.Label(ellipsize=Pango.EllipsizeMode.END, single_line_mode=True, **props)


def _setup(factory, item):
    row = Gtk.Box(orientation=Gtk.Orientation.VERTICAL)
    row.rule = Gtk.Box(height_request=1)
    row.append(row.rule)
    row.cursor = Gtk.Box(spacing=9, css_classes=["cursor"])
    row.append(row.cursor)
    row.glyph = _label(width_request=30, css_classes=["glyph"])
    row.image = Gtk.Image(pixel_size=20, width_request=30)
    row.name_label = _label(xalign=0, hexpand=True)
    row.subtitle = _label(xalign=1, max_width_chars=36, css_classes=["muted"])
    row.code = _label(xalign=1, width_request=28, css_classes=["shortcut", "muted"])
    for child in (row.glyph, row.image, row.name_label, row.subtitle, row.code):
        row.cursor.append(child)
    item.set_child(row)


def _shortcut(picker, position):
    code = picker.codes[position] if position < len(picker.codes) else ""
    prefix = picker.jump or ""
    return code[len(prefix) :] if code and code.startswith(prefix) else ""


def _bind(factory, item, picker):
    pos = item.get_position()
    row = item.get_child()
    icon, name, subtitle, section, app = "", item.get_item().get_string(), "", 0, False
    divided = separated = False
    network = picker.ranking[picker.matches[pos]][4] if picker.ranking else None
    if picker.details:
        icon, name, subtitle, _, _, section, app = picker.details[picker.matches[pos]]
        if pos:
            previous = picker.details[picker.matches[pos - 1]]
            divided = app and not previous[6]
            if picker.ranking:
                prior = picker.ranking[picker.matches[pos - 1]]
                divided = (
                    divided
                    or (prior[1] and not picker.ranking[picker.matches[pos]][1])
                    or bool(prior[4]) != bool(network)
                )
            separated = (section or 0) > (previous[5] or 0)
    row.rule.set_visible(bool(divided or separated))
    row.rule.set_css_classes(["divider"] if divided else [])
    icon = icon or ""
    emoji = (
        not network
        and len(icon) <= 12
        and re.search(r"[\u2190-\u2bff\U0001f000-\U0001faff]", icon)
    )
    row.cursor.set_size_request(-1, 27 if app else 41 if emoji else 24)
    image = bool(app and icon and (os.path.isabs(icon) or icon.isascii()))
    row.image.set_visible(image)
    row.glyph.set_visible(not image)
    if image:
        if os.path.isabs(icon):
            row.image.set_from_file(icon)
        else:
            row.image.set_from_icon_name(icon)
    else:
        row.glyph.set_css_classes(["glyph", "emoji"] if emoji else ["glyph"])
        row.glyph.set_text(icon)
    row.name_label.set_css_classes(["connected"] if network == "connected" else [])
    row.name_label.set_text(_line(name))
    row.subtitle.set_text(_line(subtitle))
    row.subtitle.set_visible(bool(subtitle))
    row.code.set_text(_shortcut(picker, pos))
    picker._shortcuts[item] = row.code


def install(picker, box, title):
    """Call at the end of Picker.__init__, including input and secret modes."""
    provider = Gtk.CssProvider()
    provider.load_from_string(_CSS % _palette())
    Gtk.StyleContext.add_provider_for_display(
        picker.window.get_display(), provider, Gtk.STYLE_PROVIDER_PRIORITY_APPLICATION
    )
    picker.panel.add_css_class("enchant")
    box.set_spacing(0)
    box.set_size_request(638, -1)
    box.set_margin_start(0)
    box.set_margin_end(0)
    box.set_margin_top(0)
    box.set_margin_bottom(0)
    title.set_visible(isinstance(picker.entry, Gtk.PasswordEntry))
    title.set_css_classes(["secret"])
    title.set_size_request(-1, 22)
    prompt = Gtk.Box(spacing=5, height_request=39, margin_start=12, margin_end=12)
    prompt.append(Gtk.Label(label="❯", width_request=11, css_classes=["arrow"]))
    box.remove(picker.entry)
    picker.entry.set_hexpand(True)
    prompt.append(picker.entry)
    box.insert_child_after(prompt, title)
    picker._footer = Gtk.Box(height_request=21, css_classes=["status"])
    picker._mode = _label(max_width_chars=24, css_classes=["mode"])
    picker._hint = _label(
        xalign=0, hexpand=True, margin_start=10, margin_end=10, css_classes=["muted"]
    )
    picker._footer.append(picker._mode)
    picker._footer.append(picker._hint)
    picker._count = Gtk.Label(margin_end=10)
    picker._footer.append(picker._count)
    box.append(picker._footer)
    if picker.view is not None:
        picker.scroll.set_min_content_height(0)
        picker.scroll.set_max_content_height(456)
        picker._shortcuts = {}
        factory = Gtk.SignalListItemFactory()
        factory.connect("setup", _setup)
        factory.connect("bind", _bind, picker)
        factory.connect("unbind", lambda _, item: picker._shortcuts.pop(item, None))
        picker.view.set_factory(factory)
    refresh(picker)


def _mode_label(mode, title, root, query):
    if mode == "expression" or root:
        for prefix, label in (
            (">>>", "HISTORY"),
            (">>", "KITTY HISTORY"),
            (">", "COMMAND"),
            ("(", "LISP"),
            ("=", "CALC"),
        ):
            if query.startswith(prefix):
                return label
    if mode in ("apps", "files", "projects", "file", "project", "project-add"):
        return mode.replace("-", " ").upper()
    return "" if root else title.strip().upper() or "PICK"


def refresh(picker):
    """Call after filtering, changing selection or jump prefix, and entering input mode."""
    if not hasattr(picker, "_footer"):  # Standalone rows may load before install.
        return
    picker._footer.set_visible(not picker.input_mode)
    title = picker.title.get_text().rstrip("…")
    root = not picker.input_mode and picker.visible is not None
    if not isinstance(picker.entry, Gtk.PasswordEntry):
        picker.entry.set_placeholder_text(
            ("Search" if root else title or "Filter") + "…"
        )
    if picker.input_mode:
        return
    picker.message.set_visible(False)
    query = picker.entry.get_text()
    mode = _mode_label(getattr(picker, "mode", ""), title, root, query)
    picker._mode.set_text(mode)
    picker._mode.set_visible(bool(mode))
    count = len(picker.matches)
    picker._count.set_visible(mode == "APPS" and count > 0)
    if picker._count.get_visible():
        picker._count.set_text(f"{count}/{len(picker.labels)}")
    for item, badge in picker._shortcuts.items():
        badge.set_text(_shortcut(picker, item.get_position()))
    pos = picker.selection.get_selected()
    error = (
        getattr(picker, "error", "")
        if query == getattr(picker, "last_query", "")
        else ""
    )
    picker._hint.set_css_classes(["error" if error else "muted"])
    if error:
        hint = error
    elif picker.jump is not None:
        hint = f"Select label {picker.jump} · Esc cancel"
    elif not count and picker.print_label:
        hint = "↵ use typed text"
    elif not count:
        hint = picker.message.get_text() or "No matches"
    else:
        hints = []
        if picker.details and pos < len(picker.matches):
            action, alt = picker.details[picker.matches[pos]][3:5]
            if action:
                hints.append("↵ " + action)
            if alt:
                hints.append("^↵ " + alt)
        if picker.nested:
            hints.append("⌫ back")
        hints.append(";label select" if picker.codes else "↵ select")
        hint = "  ".join(hints)
    picker._hint.set_text(_line(hint))
