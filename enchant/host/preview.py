"""Small, delayed previews. Never execute a selected file or follow symlinks."""
import os
import stat
from gi.repository import GLib, Gtk, GdkPixbuf, Pango


class Preview:
    def __init__(self, picker):
        self.picker = picker
        self.pending = None
        self.path = None
        self.box = Gtk.Box(orientation=Gtk.Orientation.VERTICAL, spacing=8, width_request=320,
                           margin_top=10, margin_bottom=10, margin_end=10, margin_start=10)
        self.name = Gtk.Label(xalign=0, ellipsize=Pango.EllipsizeMode.MIDDLE)
        self.name.add_css_class('heading')
        self.image = Gtk.Picture(can_shrink=True, vexpand=True)
        self.text = Gtk.Label(xalign=0, yalign=0, wrap=True, lines=18, max_width_chars=36,
                              ellipsize=Pango.EllipsizeMode.END, wrap_mode=Pango.WrapMode.WORD_CHAR)
        for item in (self.name, self.image, self.text):
            self.box.append(item)
        self.box.set_visible(False)

    def update(self, path):
        if path == self.path:
            return
        self.path = path
        if self.pending:
            GLib.source_remove(self.pending)
            self.pending = None
        self.box.set_visible(bool(path))
        self.image.set_visible(False)
        self.text.set_text('')
        if path:
            self.name.set_text(os.path.basename(path))
            self.pending = GLib.timeout_add(100, self.render)

    def render(self):
        self.pending = None
        try:
            if not stat.S_ISREG(os.lstat(self.path).st_mode):
                self.text.set_text('No preview')
                return False
            fd = os.open(self.path, os.O_RDONLY | os.O_NONBLOCK | os.O_NOFOLLOW)
            with os.fdopen(fd, 'rb') as stream:
                size = os.fstat(fd).st_size
                data = stream.read(65536)
                if data.startswith((b'\x89PNG\r\n', b'\xff\xd8\xff', b'GIF8')) and size <= 16 * 1024**2:
                    pix = GdkPixbuf.Pixbuf.new_from_file_at_scale(f'/proc/self/fd/{fd}', 320, 320, True)
                    self.image.set_pixbuf(pix)
                    self.image.set_visible(True)
                elif b'\0' not in data:
                    self.text.set_text(data.decode('utf-8', 'replace')[:4096])
                else:
                    self.text.set_text(GLib.format_size(size))
        except (OSError, GLib.Error):
            self.text.set_text('Preview unavailable')
        return False
