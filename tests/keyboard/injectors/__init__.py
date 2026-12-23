"""Platform specific key injectors for tests/keyboard/kbd_test.py.

Every injector implements the same small file protocol (see
scheme/kbd-test.scm): TeXmacs writes ``request.txt`` + ``request.go`` in the
communication directory, the injector types the requested strokes with
native key events and answers with ``response.txt`` + ``response.go``.

* macOS:   an Objective-C library injected into TeXmacs (no Accessibility
           permission needed), see macos/kbd_inject.m
* Windows: SendInput from this Python process (windows.py)
* Linux:   XTest from this Python process (x11.py; X11 or XWayland)
"""

import os
import threading
import time


class FileProtocolInjector:
    """Base class for injectors that run inside the Python test program."""

    name = "abstract"

    def __init__(self, comm_dir, get_pid):
        self.comm_dir = comm_dir
        self.get_pid = get_pid
        self._stop = threading.Event()
        self._thread = None

    # -- to be implemented ---------------------------------------------------

    def setup(self):
        """Prepare the injector (open the display, ...)."""

    def reset(self):
        """Called before each test; return a description."""
        return "reset"

    def stroke(self, mods, key):
        """Type one stroke; return a description or raise RuntimeError."""
        raise NotImplementedError

    def populate_menus(self):
        return "menus are not native on this platform"

    # -- protocol --------------------------------------------------------------

    def env(self):
        return {}

    def _path(self, name):
        return os.path.join(self.comm_dir, name)

    def start(self):
        self.setup()
        self._thread = threading.Thread(target=self._loop, daemon=True)
        self._thread.start()
        with open(self._path("ready"), "w") as f:
            f.write("ready\n")

    def stop(self):
        self._stop.set()
        if self._thread:
            self._thread.join(2)

    def _loop(self):
        while not self._stop.is_set():
            if os.path.exists(self._path("request.go")):
                try:
                    self._handle()
                except Exception as e:  # never let the thread die
                    self._answer(["error\tinjector exception: %s" % e])
            time.sleep(0.005)

    def _handle(self):
        with open(self._path("request.txt"), "rb") as f:
            req = f.read().decode("utf-8", "replace")
        os.remove(self._path("request.go"))
        os.remove(self._path("request.txt"))
        out = []
        for line in req.split("\n"):
            if not line:
                continue
            fields = line.split("\t")
            cmd = fields[0]
            try:
                if cmd == "reset":
                    out.append("ok\t" + self.reset())
                elif cmd == "populate-menus":
                    out.append("ok\t" + self.populate_menus())
                elif cmd == "stroke" and len(fields) >= 3:
                    key = "\t".join(fields[2:])
                    out.append("ok\t" + self.stroke(fields[1], key))
                else:
                    out.append("error\tbad request: " + line)
            except RuntimeError as e:
                out.append("error\t%s" % e)
        self._answer(out)

    def _answer(self, lines):
        tmp = self._path("response.tmp")
        with open(tmp, "w", encoding="utf-8") as f:
            f.write("\n".join(lines) + "\n")
        os.replace(tmp, self._path("response.txt"))
        with open(self._path("response.go"), "w") as f:
            f.write("go\n")


class InProcessInjector:
    """Injector living inside TeXmacs (macOS): only provides environment."""

    name = "in-process"

    def __init__(self, comm_dir, get_pid):
        self.comm_dir = comm_dir

    def env(self):
        return {}

    def start(self):
        pass

    def stop(self):
        pass
