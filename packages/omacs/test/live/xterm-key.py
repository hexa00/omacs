#!/usr/bin/env python3
# Copyright (C) 2026 Antoine Tremblay
# SPDX-License-Identifier: GPL-3.0-or-later
"""Deliver a Return chord to a driver-owned X11 window through XTEST."""

import ctypes
import sys


def press_return(window_id, modifier):
    x11 = ctypes.CDLL('libX11.so.6')
    xtest = ctypes.CDLL('libXtst.so.6')
    x11.XOpenDisplay.argtypes = [ctypes.c_char_p]
    x11.XOpenDisplay.restype = ctypes.c_void_p
    x11.XSetInputFocus.argtypes = [ctypes.c_void_p, ctypes.c_ulong, ctypes.c_int, ctypes.c_ulong]
    x11.XGetInputFocus.argtypes = [ctypes.c_void_p, ctypes.POINTER(ctypes.c_ulong),
                                  ctypes.POINTER(ctypes.c_int)]
    x11.XKeysymToKeycode.argtypes = [ctypes.c_void_p, ctypes.c_ulong]
    x11.XKeysymToKeycode.restype = ctypes.c_ubyte
    x11.XSync.argtypes = [ctypes.c_void_p, ctypes.c_int]
    x11.XCloseDisplay.argtypes = [ctypes.c_void_p]
    xtest.XTestFakeKeyEvent.argtypes = [ctypes.c_void_p, ctypes.c_uint, ctypes.c_int, ctypes.c_ulong]
    display = x11.XOpenDisplay(None)
    if not display:
        raise RuntimeError('XTEST could not open the display')
    try:
        x11.XSetInputFocus(display, window_id, 1, 0)
        focused = ctypes.c_ulong()
        revert_to = ctypes.c_int()
        x11.XGetInputFocus(display, ctypes.byref(focused), ctypes.byref(revert_to))
        if focused.value != window_id:
            raise RuntimeError(f'X input focus is 0x{focused.value:x}, expected 0x{window_id:x}')
        keysyms = {'Shift_L': 0xffe1, 'Control_L': 0xffe3}
        chord = ([keysyms[modifier]] if modifier else []) + [0xff0d]  # XK_Return
        codes = [x11.XKeysymToKeycode(display, keysym) for keysym in chord]
        if not all(codes):
            raise RuntimeError(f'X11 could not map {modifier}+Return')
        pressed = []
        try:
            for code in codes:
                if not xtest.XTestFakeKeyEvent(display, code, 1, 0):
                    raise RuntimeError(f'XTEST rejected {modifier}+Return')
                pressed.append(code)
        finally:
            for code in reversed(pressed):
                xtest.XTestFakeKeyEvent(display, code, 0, 0)
        x11.XSync(display, 0)
    finally:
        x11.XCloseDisplay(display)


if __name__ == '__main__':
    press_return(int(sys.argv[1], 0), sys.argv[2] if len(sys.argv) > 2 else '')
