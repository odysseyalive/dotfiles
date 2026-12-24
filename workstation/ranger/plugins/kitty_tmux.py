"""Kitty image previews in ranger, inside tmux as well as outside it.

ranger's own kitty method refuses to run under tmux, and forcing it hangs
ranger: it waits for kitty's replies, which tmux swallows. ueberzugpp's kitty
output draws nothing under tmux 3.8 either. This replaces the "kitty" method
with one that, when $TMUX is set, sends the image through tmux's passthrough
(tmux.conf turns on allow-passthrough), places it by absolute terminal position
from the pane's offset, and asks kitty not to reply (q=2), so nothing waits.
Outside tmux it is ranger's stock kitty method.
"""

import base64
import fcntl
import os
import struct
import subprocess
import sys
import termios
import warnings
from tempfile import NamedTemporaryFile

from ranger.ext.img_display import KittyImageDisplayer, register_image_displayer


@register_image_displayer("kitty")
class KittyTmuxImageDisplayer(KittyImageDisplayer):
    def __init__(self):
        super().__init__()
        self.in_tmux = bool(os.environ.get("TMUX"))
        self.shown = None

    @staticmethod
    def _tmux(fmt):
        try:
            return subprocess.run(["tmux", "display", "-p", fmt], capture_output=True,
                                  text=True, timeout=2, check=True).stdout.split()
        except (OSError, subprocess.SubprocessError):
            return []

    def _late_init(self):
        if not self.in_tmux:
            super()._late_init()
            return
        import PIL.Image
        self.backend = PIL.Image
        self.stream = False  # kitty reads the image from a local temp file
        # Cell size in pixels: tmux passes the pane's pixel size on to the pty.
        ret = fcntl.ioctl(sys.stdout, termios.TIOCGWINSZ, struct.pack("HHHH", 0, 0, 0, 0))
        rows, cols, x_px, y_px = struct.unpack("HHHH", ret)
        if x_px and y_px:
            self.pix_row, self.pix_col = x_px // cols, y_px // rows
        else:
            cell = self._tmux("#{client_cell_width} #{client_cell_height}")
            self.pix_row, self.pix_col = (int(cell[0]), int(cell[1])) if len(cell) == 2 \
                and all(c.isdigit() and int(c) for c in cell) else (10, 20)
        self.needs_late_init = False

    def _send(self, data):
        # One passthrough sequence; tmux wants every ESC inside it doubled.
        self.stdbout.write(b"\x1bPtmux;" + data.replace(b"\x1b", b"\x1b\x1b") + b"\x1b\\")
        self.stdbout.flush()

    def _delete(self):
        if self.shown is not None:
            self._send(b"".join(self._format_cmd_str({"a": "d", "d": "I", "i": self.shown, "q": 2})))
            self.shown = None

    def draw(self, path, start_x, start_y, width, height):
        if not self.in_tmux:
            super().draw(path, start_x, start_y, width, height)
            return
        if self.needs_late_init:
            self._late_init()
        self._delete()

        with warnings.catch_warnings():
            warnings.simplefilter("ignore", self.backend.DecompressionBombWarning)
            image = self.backend.open(path)
        box = (width * self.pix_row, height * self.pix_col)
        if image.width > box[0] or image.height > box[1]:
            scale = min(box[0] / image.width, box[1] / image.height)
            image = image.resize((max(1, int(scale * image.width)), max(1, int(scale * image.height))),
                                 self.backend.LANCZOS)
        if image.mode not in ("RGB", "RGBA"):
            image = image.convert("RGB")
        # kitty deletes a t=t file itself only when its name says it may.
        with NamedTemporaryFile(prefix="tty-graphics-protocol-ranger-", suffix=".png",
                                dir="/tmp", delete=False) as tmpf:
            image.save(tmpf, format="png", compress_level=0)
            payload = base64.standard_b64encode(tmpf.name.encode(self.fsenc))

        offset = self._tmux("#{pane_top} #{pane_left}")
        top, left = (int(offset[0]), int(offset[1])) if len(offset) == 2 else (0, 0)
        self.image_id += 1
        cmds = {"a": "T", "i": self.image_id, "t": "t", "f": 100, "q": 2, "C": 1}
        data = b"\x1b7" + b"\x1b[%d;%dH" % (top + int(start_y) + 1, left + int(start_x) + 1)
        data += b"".join(self._format_cmd_str(cmds, payload=payload)) + b"\x1b8"
        self._send(data)
        self.shown = self.image_id

    def clear(self, start_x, start_y, width, height):
        if not self.in_tmux:
            super().clear(start_x, start_y, width, height)
            return
        self._delete()
        self.fm.ui.win.redrawwin()
        self.fm.ui.win.refresh()

    def quit(self):
        if self.in_tmux:
            self._delete()
        else:
            super().quit()
