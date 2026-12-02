import json
import os
import queue
import subprocess
import threading

from .config import ENGINE_COMMAND, ENGINE_TIMEOUT, PROJECT_ROOT


class EngineError(RuntimeError):
    pass


class HaskellEngine:
    def __init__(self):
        self.process = None
        self.responses = queue.Queue()
        self.lock = threading.Lock()

    @staticmethod
    def _read_stdout(process, responses):
        try:
            for line in process.stdout:
                responses.put(line)
        finally:
            responses.put(None)

    def _start_unlocked(self):
        if self.process is not None and self.process.poll() is None:
            return

        self.responses = queue.Queue()
        self.process = subprocess.Popen(
            ENGINE_COMMAND,
            cwd=str(PROJECT_ROOT),
            stdin=subprocess.PIPE,
            stdout=subprocess.PIPE,
            stderr=None,
            text=True,
            encoding="utf-8",
            bufsize=1,
            creationflags=(
                subprocess.CREATE_NEW_PROCESS_GROUP if os.name == "nt" else 0
            ),
        )
        reader = threading.Thread(
            target=self._read_stdout,
            args=(self.process, self.responses),
            daemon=True,
        )
        reader.start()

    def start(self):
        with self.lock:
            self._start_unlocked()

    def _stop_unlocked(self):
        process = self.process
        self.process = None
        if process is None:
            return

        if process.stdin:
            try:
                process.stdin.close()
            except OSError:
                pass

        try:
            process.wait(timeout=5)
        except subprocess.TimeoutExpired:
            process.terminate()
            try:
                process.wait(timeout=5)
            except subprocess.TimeoutExpired:
                process.kill()
                process.wait()

        if process.stdout:
            process.stdout.close()

    def stop(self):
        with self.lock:
            self._stop_unlocked()

    def request(self, command, **kwargs):
        with self.lock:
            self._start_unlocked()
            payload = {"command": command, **kwargs}
            try:
                if self.process.stdin is None:
                    raise EngineError("Engine stdin is unavailable")
                self.process.stdin.write(json.dumps(payload) + "\n")
                self.process.stdin.flush()
                line = self.responses.get(timeout=ENGINE_TIMEOUT)
                if line is None:
                    raise EngineError("Haskell engine terminated")
                response = json.loads(line)
                if not isinstance(response, dict):
                    raise EngineError("Invalid engine response")
            except (
                OSError,
                UnicodeError,
                json.JSONDecodeError,
                queue.Empty,
                EngineError,
            ) as error:
                self._stop_unlocked()
                raise EngineError(f"Engine communication failed: {error}") from error
            return response


engine = HaskellEngine()
