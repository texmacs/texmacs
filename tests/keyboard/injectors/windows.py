"""Windows injector: types the strokes with SendInput (ctypes, no dependency).

The characters are mapped to virtual keys with VkKeyScanEx for the keyboard
layout of the TeXmacs window, like a user would type them: AltGr characters
are typed with left Ctrl + right Alt (what the AltGr key really sends), dead
key characters with "dead key, space".

The TeXmacs window must be in the foreground: the injector brings it to the
front before each stroke and reports an error if this is impossible (do not
use the mouse or the keyboard while the test is running).
"""

import ctypes
import os
import time
from ctypes import wintypes

from . import FileProtocolInjector

user32 = ctypes.WinDLL("user32", use_last_error=True)

INPUT_KEYBOARD = 1
KEYEVENTF_EXTENDEDKEY = 0x0001
KEYEVENTF_KEYUP = 0x0002
MAPVK_VK_TO_VSC = 0
MAPVK_VK_TO_CHAR = 2

VK_SHIFT, VK_CONTROL, VK_MENU = 0x10, 0x11, 0x12
VK_LCONTROL, VK_RCONTROL = 0xA2, 0xA3
VK_LMENU, VK_RMENU, VK_LWIN = 0xA4, 0xA5, 0x5B
VK_SPACE = 0x20

WM_INPUTLANGCHANGEREQUEST = 0x0050
KLF_ACTIVATE = 0x00000001

NAMED = {
    "space": 0x20, "tab": 0x09, "return": 0x0D, "enter": 0x0D,
    "escape": 0x1B, "backspace": 0x08, "delete": 0x2E, "insert": 0x2D,
    "home": 0x24, "end": 0x23, "pageup": 0x21, "pagedown": 0x22,
    "left": 0x25, "up": 0x26, "right": 0x27, "down": 0x28,
}
NAMED.update({"F%d" % i: 0x6F + i for i in range(1, 25)})

EXTENDED = {0x2E, 0x2D, 0x24, 0x23, 0x21, 0x22, 0x25, 0x26, 0x27, 0x28,
            VK_RMENU, VK_LWIN, 0xA3}

ULONG_PTR = ctypes.c_size_t


class KEYBDINPUT(ctypes.Structure):
    _fields_ = [("wVk", wintypes.WORD), ("wScan", wintypes.WORD),
                ("dwFlags", wintypes.DWORD), ("time", wintypes.DWORD),
                ("dwExtraInfo", ULONG_PTR)]


class MOUSEINPUT(ctypes.Structure):
    _fields_ = [("dx", wintypes.LONG), ("dy", wintypes.LONG),
                ("mouseData", wintypes.DWORD), ("dwFlags", wintypes.DWORD),
                ("time", wintypes.DWORD), ("dwExtraInfo", ULONG_PTR)]


class _INPUTUNION(ctypes.Union):
    _fields_ = [("ki", KEYBDINPUT), ("mi", MOUSEINPUT)]


class INPUT(ctypes.Structure):
    _fields_ = [("type", wintypes.DWORD), ("u", _INPUTUNION)]


WNDENUMPROC = ctypes.WINFUNCTYPE(wintypes.BOOL, wintypes.HWND, wintypes.LPARAM)

# 64 bit safe prototypes
user32.EnumWindows.argtypes = [WNDENUMPROC, wintypes.LPARAM]
user32.GetWindowThreadProcessId.argtypes = [wintypes.HWND,
                                            ctypes.POINTER(wintypes.DWORD)]
user32.GetWindowThreadProcessId.restype = wintypes.DWORD
user32.IsWindowVisible.argtypes = [wintypes.HWND]
user32.IsWindow.argtypes = [wintypes.HWND]
user32.SetForegroundWindow.argtypes = [wintypes.HWND]
user32.GetForegroundWindow.restype = wintypes.HWND
user32.GetKeyboardLayout.argtypes = [wintypes.DWORD]
user32.GetKeyboardLayout.restype = wintypes.HKL
user32.VkKeyScanExW.argtypes = [wintypes.WCHAR, wintypes.HKL]
user32.VkKeyScanExW.restype = ctypes.c_short
user32.MapVirtualKeyW.argtypes = [wintypes.UINT, wintypes.UINT]
user32.MapVirtualKeyW.restype = wintypes.UINT
user32.MapVirtualKeyExW.argtypes = [wintypes.UINT, wintypes.UINT, wintypes.HKL]
user32.MapVirtualKeyExW.restype = wintypes.UINT
user32.ToUnicodeEx.argtypes = [
    wintypes.UINT, wintypes.UINT, ctypes.POINTER(ctypes.c_ubyte),
    wintypes.LPWSTR, ctypes.c_int, wintypes.UINT, wintypes.HKL,
]
user32.ToUnicodeEx.restype = ctypes.c_int
user32.LoadKeyboardLayoutW.argtypes = [wintypes.LPCWSTR, wintypes.UINT]
user32.LoadKeyboardLayoutW.restype = wintypes.HKL
user32.PostMessageW.argtypes = [wintypes.HWND, wintypes.UINT, wintypes.WPARAM, wintypes.LPARAM]
user32.PostMessageW.restype = wintypes.BOOL
user32.SendInput.argtypes = [wintypes.UINT, ctypes.POINTER(INPUT), ctypes.c_int]
user32.SendInput.restype = wintypes.UINT


class WindowsInjector(FileProtocolInjector):
    name = "windows-sendinput"

    def env(self):
        # Avoid texmacs_attach_console() redirecting stdout away from texmacs.log
        return {"MSYSTEM": "MINGW64"}

    def setup(self):
        self.hwnd = None
        self._layout_applied = False
        self._target_klid = os.environ.get("TMKBD_WIN_LAYOUT", "").strip()
        self._target_hkl = None

    # -- window --------------------------------------------------------------

    def _apply_layout(self):
        if not self._target_klid or self._layout_applied or not self.hwnd:
            return
        hkl = user32.LoadKeyboardLayoutW(self._target_klid, KLF_ACTIVATE)
        if not hkl:
            raise RuntimeError("LoadKeyboardLayoutW failed for %r (error %d)"
                               % (self._target_klid, ctypes.get_last_error()))
        self._target_hkl = hkl
        user32.PostMessageW(self.hwnd, WM_INPUTLANGCHANGEREQUEST, 0, hkl)
        for _ in range(30):
            time.sleep(0.05)
            if (self._layout() & 0xFFFFFFFF) == (hkl & 0xFFFFFFFF):
                break
        else:
            raise RuntimeError("window layout did not switch to %r (got 0x%x, expected 0x%x)"
                               % (self._target_klid, self._layout() & 0xFFFFFFFF, hkl & 0xFFFFFFFF))
        self._layout_applied = True

    def _find_window(self):
        pid = self.get_pid()
        found = []

        def cb(hwnd, _lparam):
            p = wintypes.DWORD()
            user32.GetWindowThreadProcessId(hwnd, ctypes.byref(p))
            if p.value == pid and user32.IsWindowVisible(hwnd):
                found.append(hwnd)
            return True

        user32.EnumWindows(WNDENUMPROC(cb), 0)
        return found[0] if found else None

    def _foreground(self):
        if not self.hwnd or not user32.IsWindow(self.hwnd):
            self.hwnd = self._find_window()
        if not self.hwnd:
            raise RuntimeError("TeXmacs window not found")
        fg = user32.GetForegroundWindow()
        p = wintypes.DWORD()
        user32.GetWindowThreadProcessId(fg, ctypes.byref(p))
        if p.value != self.get_pid():
            # usual trick to be allowed to change the foreground window
            self._send([(VK_MENU, False), (VK_MENU, True)])
            user32.SetForegroundWindow(self.hwnd)
            time.sleep(0.05)
            fg = user32.GetForegroundWindow()
            user32.GetWindowThreadProcessId(fg, ctypes.byref(p))
            if p.value != self.get_pid():
                raise RuntimeError("cannot bring the TeXmacs window to the foreground")
        self._apply_layout()

    def _layout(self):
        tid = user32.GetWindowThreadProcessId(self.hwnd, None)
        return user32.GetKeyboardLayout(tid)

    def _is_dead_key(self, vk, shift_state, hkl):
        keystate = (ctypes.c_ubyte * 256)()
        if shift_state & 1:
            keystate[VK_SHIFT] = 0x80
        if (shift_state & 6) == 6:
            keystate[VK_CONTROL] = 0x80
            keystate[VK_MENU] = 0x80
        else:
            if shift_state & 2:
                keystate[VK_CONTROL] = 0x80
            if shift_state & 4:
                keystate[VK_MENU] = 0x80
        buf = ctypes.create_unicode_buffer(8)
        scan = user32.MapVirtualKeyExW(vk, MAPVK_VK_TO_VSC, hkl)
        # Flag 0x4: do not change keyboard state (Windows 10 1607+)
        r = user32.ToUnicodeEx(vk, scan, keystate, buf, 8, 0x4, hkl)
        return r < 0

    # -- sending -------------------------------------------------------------

    def _send(self, keys):
        arr = (INPUT * len(keys))()
        for i, item in enumerate(keys):
            if len(item) == 3:
                vk, up, ext = item
            else:
                vk, up = item
                ext = vk in EXTENDED
            flags = KEYEVENTF_KEYUP if up else 0
            if ext:
                flags |= KEYEVENTF_EXTENDEDKEY
            scan = user32.MapVirtualKeyW(vk, MAPVK_VK_TO_VSC)
            arr[i].type = INPUT_KEYBOARD
            arr[i].u.ki = KEYBDINPUT(vk, scan, flags, 0, 0)
        n = user32.SendInput(len(keys), arr, ctypes.sizeof(INPUT))
        if n != len(keys):
            raise RuntimeError("SendInput failed (error %d)" % ctypes.get_last_error())

    def _chord(self, mods, vk, extended=None):
        ext = (vk in EXTENDED) if extended is None else extended
        seq = [(m, False) for m in mods] + [(vk, False, ext), (vk, True, ext)]
        seq += [(m, True) for m in reversed(mods)]
        self._send(seq)

    def reset(self):
        return "reset"

    def stroke(self, mods, key):
        self._foreground()
        hkl = self._layout()
        if "H" in mods:
            raise RuntimeError("hyper modifier not available")
        dead = False
        shift_state = 0
        if key in NAMED:
            vk = NAMED[key]
        else:
            if len(key) != 1:
                raise RuntimeError("cannot type %r" % key)
            res = user32.VkKeyScanExW(key, hkl)
            if res == -1:
                raise RuntimeError("character %r not on the keyboard layout" % key)
            res &= 0xFFFF
            vk = res & 0xFF
            shift_state = (res >> 8) & 0xFF
            dead = self._is_dead_key(vk, shift_state, hkl)
            dead = dead and not ({VK_CONTROL, VK_MENU, VK_LWIN} & set(mods_vk(mods)))
        needs_altgr = (shift_state & 6) == 6
        vmods = []
        if "C" in mods:
            vmods.append(VK_RCONTROL if needs_altgr else VK_CONTROL)
        if "A" in mods:
            vmods.append(VK_LMENU if needs_altgr else VK_MENU)
        if "S" in mods or (shift_state & 1):
            vmods.append(VK_SHIFT)
        if "M" in mods:
            vmods.append(VK_LWIN)
        if needs_altgr:                         # AltGr
            vmods += [VK_LCONTROL, VK_RMENU]
        else:
            if shift_state & 2 and VK_CONTROL not in vmods:
                vmods.append(VK_CONTROL)
            if shift_state & 4 and VK_MENU not in vmods:
                vmods.append(VK_MENU)
        self._chord(vmods, vk, extended=True if key == "enter" else None)
        desc = "vk=0x%02x mods=%s" % (vk, ",".join("0x%02x" % m for m in vmods))
        if dead:
            self._chord([], VK_SPACE)
            desc += " (dead key) + space"
        time.sleep(0.01)
        return desc


def mods_vk(mods):
    r = []
    if "C" in mods:
        r.append(VK_CONTROL)
    if "A" in mods:
        r.append(VK_MENU)
    if "M" in mods:
        r.append(VK_LWIN)
    return r
