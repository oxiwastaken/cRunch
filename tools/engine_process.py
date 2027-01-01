"""Runs an engine as a separate program and talks to it through its text
protocol, without trusting it: it may crash, hang or reply with nonsense."""

import os
import select
import shlex
import subprocess
import tempfile
import time

# A reply is one short line. Anything longer is not going to become one.
LONGEST_REPLY = 1000
STARTUP_SECONDS = 10


class EngineFailure(Exception):
    """What an engine did wrong. kind is crash, timeout or illegal."""

    def __init__(self, kind, detail):
        super().__init__(f"{kind}: {detail}")
        self.kind = kind
        self.detail = detail


class EngineProcess:
    """A running engine, as a context manager that always ends the process.

    command is split like a shell would, but no shell runs it. Raises OSError
    if there is no such program.
    """

    def __init__(self, command):
        # A file, because an engine that fills up a pipe nobody reads stops.
        self.errors = tempfile.TemporaryFile()
        try:
            # In a session of its own, so that Ctrl-C reaches only the match
            # and does not look like a crash of the engine.
            self.process = subprocess.Popen(
                shlex.split(command), stdin=subprocess.PIPE,
                stdout=subprocess.PIPE, stderr=self.errors, bufsize=0,
                start_new_session=True)
        except BaseException:
            self.errors.close()
            raise
        self.unread = b""

    def __enter__(self):
        return self

    def __exit__(self, *_):
        self.process.kill()
        self.process.wait()
        self.process.stdin.close()
        self.process.stdout.close()
        self.errors.close()

    def wait_until_ready(self):
        """Starting up takes time that should not count as thinking."""
        reply, _ = self.ask("perft 1", STARTUP_SECONDS)
        if not reply.isdigit():
            raise EngineFailure("illegal", f"replied {reply!r} to 'perft 1'")

    def send(self, line):
        try:
            self.process.stdin.write(line.encode() + b"\n")
        except BrokenPipeError:
            raise self.crash() from None

    def ask(self, line, seconds):
        """The reply to line, and how many seconds it took. Raises
        EngineFailure if there is none within `seconds`."""
        begin = time.perf_counter()
        self.send(line)
        while b"\n" not in self.unread:
            left = begin + seconds - time.perf_counter()
            if left <= 0 or not select.select([self.process.stdout], [], [], left)[0]:
                raise EngineFailure(
                    "timeout", f"no reply to {line!r} in {seconds * 1000:.0f} ms")
            data = os.read(self.process.stdout.fileno(), 4096)
            if not data:
                raise self.crash()
            self.unread += data
            if len(self.unread) > LONGEST_REPLY:
                raise EngineFailure("illegal", f"endless reply to {line!r}")
        taken = time.perf_counter() - begin
        if taken > seconds:
            raise EngineFailure(
                "timeout", f"replied to {line!r} after {taken * 1000:.0f} ms")
        reply, _, self.unread = self.unread.partition(b"\n")
        return reply.decode(errors="replace").strip(), taken

    def crash(self):
        """The failure to report once the engine has closed its output."""
        try:
            code = self.process.wait(timeout=1)
        except subprocess.TimeoutExpired:
            return EngineFailure("crash", "closed its output")
        size = self.errors.seek(0, os.SEEK_END)
        self.errors.seek(max(0, size - 300))
        said = self.errors.read().decode(errors="replace").strip()
        return EngineFailure("crash", f"exit code {code}" + (f": {said}" if said else ""))
