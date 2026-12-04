# Copyright (C) 2026  Antoine Tremblay
# SPDX-License-Identifier: GPL-3.0-or-later
"""XTest keyboard input and ffmpeg output for the private Xvfb display."""

from ctypes import CDLL, POINTER, byref, c_char_p, c_int, c_uint, c_ulong, c_void_p
import os
from pathlib import Path
import subprocess
import time

WIDTH = 1120
HEIGHT = 650
BAND = 50
VIDEO_FPS = 24
WEBP_FPS = 12

ALIASES = {"RET": "Return", "TAB": "Tab", "SPC": "space", "ESC": "Escape", "DEL": "BackSpace",
           "<return>": "Return", "<tab>": "Tab", "<backtab>": "ISO_Left_Tab", "<escape>": "Escape",
           "<backspace>": "BackSpace", "<delete>": "Delete", "<left>": "Left", "<right>": "Right",
           "<up>": "Up", "<down>": "Down", "<home>": "Home", "<end>": "End", "<next>": "Next",
           "<prior>": "Prior", "<insert>": "Insert"}
MODIFIERS = {"C": "Control_L", "M": "Alt_L", "S": "Shift_L", "s": "Super_L"}


def native(library, name, result, *arguments):
    function = getattr(library, name)
    function.restype = result
    function.argtypes = arguments
    return function


class Keyboard:
    def __init__(self, display):
        x11 = CDLL("libX11.so.6")
        xtst = CDLL("libXtst.so.6")
        self.display = native(x11, "XOpenDisplay", c_void_p, c_char_p)(os.fsencode(display))
        if not self.display:
            raise RuntimeError(f"Cannot connect XTest to display {display}")
        self.close_display = native(x11, "XCloseDisplay", c_int, c_void_p)
        self.focus = native(x11, "XSetInputFocus", c_int, c_void_p, c_ulong, c_int, c_ulong)
        self.sync = native(x11, "XSync", c_int, c_void_p, c_int)
        self.symbol = native(x11, "XStringToKeysym", c_ulong, c_char_p)
        self.event = native(xtst, "XTestFakeKeyEvent", c_int, c_void_p, c_uint, c_int, c_ulong)
        keycodes = native(x11, "XDisplayKeycodes", c_int, c_void_p, POINTER(c_int), POINTER(c_int))
        mapping = native(x11, "XGetKeyboardMapping", POINTER(c_ulong),
                         c_void_p, c_uint, c_int, POINTER(c_int))
        low, high, levels = c_int(), c_int(), c_int()
        keycodes(self.display, byref(low), byref(high))
        symbols = mapping(self.display, low.value, high.value - low.value + 1, byref(levels))
        self.keymap = {}
        for code in range(low.value, high.value + 1):
            for level in range(min(levels.value, 2)):
                symbol = symbols[(code - low.value) * levels.value + level]
                if symbol:
                    self.keymap.setdefault(symbol, (code, bool(level)))
        native(x11, "XFree", c_int, c_void_p)(symbols)

    def close(self):
        self.close_display(self.display)

    def focus_frame(self, window):
        # RevertToParent, CurrentTime. Only a window on our Xvfb is reachable.
        self.focus(self.display, window, 2, 0)
        self.sync(self.display, 0)

    def send(self, key, *, literal=False):
        modifiers = []
        while not literal and len(key) > 2 and key[1] == "-" and key[0] in MODIFIERS:
            modifiers.append(MODIFIERS[key[0]])
            key = key[2:]
        if key in ("\n", "\t"):
            symbol = self.symbol(b"Return" if key == "\n" else b"Tab")
        elif len(key) == 1:
            symbol = ord(key)
        else:
            name = ALIASES.get(key, key.strip("<>"))
            if name.startswith("f") and name[1:].isdigit():
                name = name.upper()
            symbol = self.symbol(name.encode())
        if symbol not in self.keymap:
            raise ValueError(f"Key is not on the Xvfb keyboard: {key!r}")
        code, shifted = self.keymap[symbol]
        if shifted and "Shift_L" not in modifiers:
            modifiers.append("Shift_L")
        modifier_codes = [self.keymap[self.symbol(name.encode())][0] for name in modifiers]
        for modifier in modifier_codes:
            self.event(self.display, modifier, 1, 0)
        self.event(self.display, code, 1, 0)
        self.event(self.display, code, 0, 0)
        for modifier in reversed(modifier_codes):
            self.event(self.display, modifier, 0, 0)
        self.sync(self.display, 0)


def grab(display, fps):
    return ["ffmpeg", "-hide_banner", "-loglevel", "error", "-y", "-f", "x11grab", "-draw_mouse", "0",
            "-video_size", f"{WIDTH}x{HEIGHT}", "-framerate", str(fps), "-i", f"{display}+0,0"]


def screenshot(env, path):
    subprocess.run(grab(env["DISPLAY"], VIDEO_FPS) + ["-frames:v", "1", "-threads", "1", path],
                   env=env, check=True, timeout=10)


def capture_args(display, path):
    return grab(display, VIDEO_FPS) + ["-an", "-c:v", "libx264", "-preset", "ultrafast", "-crf", "12",
                                      "-threads", "2", "-pix_fmt", "yuv444p", path]


def subtitle_time(seconds):
    minutes, centiseconds = divmod(round(seconds * 100), 6000)
    hours, minutes = divmod(minutes, 60)
    seconds, centiseconds = divmod(centiseconds, 100)
    return f"{hours}:{minutes:02}:{seconds:02}.{centiseconds:02}"


def escape_ass(text):
    return text.translate(str.maketrans({"\\": "＼", "{": "(", "}": ")", "\n": " "}))


def subtitles(path, captions, duration):
    header = f"""[Script Info]
ScriptType: v4.00+
PlayResX: {WIDTH}
PlayResY: {HEIGHT + BAND}
WrapStyle: 2

[V4+ Styles]
Format: Name, Fontname, Fontsize, PrimaryColour, SecondaryColour, OutlineColour, BackColour, Bold, Italic, Underline, StrikeOut, ScaleX, ScaleY, Spacing, Angle, BorderStyle, Outline, Shadow, Alignment, MarginL, MarginR, MarginV, Encoding
Style: Caption,Cousine,24,&H00DDE1E9,&H00DDE1E9,&H00000000,&H00000000,0,0,0,0,100,100,0,0,1,0,0,1,24,24,15,1

[Events]
Format: Layer, Start, End, Style, Name, MarginL, MarginR, MarginV, Effect, Text
"""
    stop_times = [caption[0] for caption in captions[1:]] + [duration]
    with path.open("w", encoding="utf-8") as output:
        output.write(header)
        for (start, key, label), end in zip(captions, stop_times):
            prefix = r"{\b1\c&HFFB68A&}" + escape_ass(key) + r"{\r}\h\h" if key else ""
            text = prefix + escape_ass(label)
            output.write(f"Dialogue: 0,{subtitle_time(start)},{subtitle_time(end)},Caption,,0,0,0,,{text}\n")


def encode(env, root, captions):
    source = root / "capture.mkv"
    duration = float(subprocess.check_output(
        ["ffprobe", "-v", "error", "-show_entries", "format=duration", "-of", "csv=p=0", source],
        env=env, text=True, timeout=10))
    if not 15 <= duration <= 60:
        raise RuntimeError(f"Clip is {duration:.2f}s; the target is 15–60s")
    subtitles(root / "captions.ass", captions, duration)
    base = ["ffmpeg", "-hide_banner", "-loglevel", "error", "-y", "-filter_threads", "1", "-i", source,
            "-an", "-vf"]
    band = (f"pad={WIDTH}:{HEIGHT + BAND}:0:0:0x20252d,"
            f"drawbox=0:{HEIGHT}:{WIDTH}:1:0x3b4250:fill,subtitles=captions.ass")
    outputs = (root / "clip.mp4", root / "clip.webp")
    subprocess.run(base + [band, "-c:v", "libx264", "-preset", "slow", "-crf", "21", "-threads", "2",
                           "-pix_fmt", "yuv420p", "-movflags", "+faststart", outputs[0]],
                   cwd=root, env=env, check=True, timeout=180)
    subprocess.run(base + [f"fps={WEBP_FPS},{band}", "-c:v", "libwebp_anim", "-loop", "0", "-threads", "2",
                           "-lossless", "0", "-quality", "77", "-compression_level", "6", outputs[1]],
                   cwd=root, env=env, check=True, timeout=180)
    for path in outputs:
        size = path.stat().st_size
        if size > 1_500_000:
            raise RuntimeError(f"{path.suffix} is {size:,} bytes; the target is at most 1,500,000")
    return outputs, duration
