"""Check and acquire foreground only for the disposable Studio child."""

from contextlib import contextmanager
import ctypes as C
import os

from smoke import wait


class Workspace:
    def __init__(self):
        self.appkit = C.CDLL("/System/Library/Frameworks/AppKit.framework/AppKit")
        self.objc = C.CDLL("/usr/lib/libobjc.A.dylib")
        for name in ("objc_getClass", "sel_registerName"):
            function = getattr(self.objc, name)
            function.restype, function.argtypes = C.c_void_p, [C.c_char_p]

    def call(self, receiver, selector, result=C.c_void_p):
        dispatch = C.CFUNCTYPE(result, C.c_void_p, C.c_void_p)(("objc_msgSend", self.objc))
        return dispatch(receiver, self.objc.sel_registerName(selector.encode()))

    @contextmanager
    def pool(self):
        allocated = self.call(self.objc.objc_getClass(b"NSAutoreleasePool"), "alloc")
        pool = self.call(allocated, "init")
        try:
            yield
        finally:
            self.call(pool, "drain", result=None)

    def frontmost_pid(self, cf):
        with self.pool():
            # AppKit's observable application values advance on the main run loop.
            run = cf.CFRunLoopRunInMode
            run.restype, run.argtypes = C.c_int32, [C.c_void_p, C.c_double, C.c_bool]
            run(C.c_void_p.in_dll(cf, "kCFRunLoopDefaultMode"), 0.001, True)
            workspace = self.call(self.objc.objc_getClass(b"NSWorkspace"), "sharedWorkspace")
            frontmost = self.call(workspace, "frontmostApplication")
            return self.call(frontmost, "processIdentifier", result=C.c_int) if frontmost else None


class OwnedFixtureForeground:
    def __init__(self, mac, child, binary, title):
        self.mac = mac
        self.child = child
        self.binary = binary
        self.title = title
        self.workspace = Workspace()
        self._require_executable()
        self._require_ax_owner(self.mac.app)

    def _require_child(self):
        if self.mac.child is not self.child or self.mac.pid != self.child.pid or self.child.poll() is not None:
            raise RuntimeError("Disposable Studio app is unavailable")

    def _require_ax_owner(self, node):
        pid = C.c_int()
        get_pid = self.mac.ax.AXUIElementGetPid
        get_pid.restype, get_pid.argtypes = C.c_int, [C.c_void_p, C.POINTER(C.c_int)]
        if get_pid(node, C.byref(pid)) or pid.value != self.child.pid:
            raise RuntimeError("The AX target is not the disposable child")

    def _require_executable(self):
        self._require_child()
        # Compare the live executable to the exact package binary. A title or
        # bundle identifier can identify more than one running app.
        proc = C.CDLL("/usr/lib/libproc.dylib").proc_pidpath
        proc.restype, proc.argtypes = C.c_int, [C.c_int, C.c_void_p, C.c_uint32]
        path = C.create_string_buffer(4096)
        if proc(self.child.pid, path, len(path)) <= 0 or os.fsdecode(path.value) != str(self.binary.resolve(strict=True)):
            raise RuntimeError("The live child is not the sealed app executable")

    def owns_foreground(self):
        self._require_child()
        if self.workspace.frontmost_pid(self.mac.cf) != self.child.pid:
            return False
        value = self.mac.attr(self.mac.app, "AXFrontmost")
        try:
            return value == self.mac.true
        finally:
            if value:
                self.mac.release(value)

    def acquire(self):
        if not self.owns_foreground():
            self._activate()
            wait(self.owns_foreground, "the exact app owns foreground in AppKit and AX",
                 self.child, timeout=5)

    @contextmanager
    def key_route(self):
        from mac_input_source import foreground_keys

        original = self.mac.post_key
        try:
            foreground_keys(self.mac)
            post = self.mac.post_key

            def checked_post(pid, event):
                if pid != self.child.pid or not self.owns_foreground():
                    raise RuntimeError("Disposable Studio app lost foreground before a key")
                post(pid, event)

            self.mac.post_key = checked_post
            yield
        finally:
            self.mac.post_key = original

    def _activate(self):
        import session

        self._require_executable()
        self._require_ax_owner(self.mac.app)
        with session.retained(self.mac, wait(lambda: self.mac.window(self.title), "the owned window",
                                             self.child, timeout=5)) as window:
            self._require_child()
            self._require_ax_owner(window)
            # Same scoped activation used by GPUIO's native IME fixture.
            self.mac.set(self.mac.app, "AXFrontmost", self.mac.true)
            self.mac.perform(window, "AXRaise")
