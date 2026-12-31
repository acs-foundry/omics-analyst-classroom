"""Pool de workers R persistentes (T05).

Cada worker es un proceso `Rscript` que ejecuta `omicsanalyst::oa_worker_loop()`: carga Bioconductor una sola vez y
atiende peticiones JSON por stdin. Las líneas de protocolo llevan la marca `@@OA@@ `; cualquier otra salida de R se
ignora. Un worker que supera su tiempo se mata; uno que muere se sustituye en la siguiente petición.
"""

from __future__ import annotations

import itertools
import json
import os
import queue
import resource
import subprocess
import threading
import time
from collections.abc import Callable
from typing import Any

from oa.engine import EngineError, r_libs, rscript

PROTOCOL_VERSION = 1
MARK = "@@OA@@ "
_EOF = object()


class WorkerDied(EngineError):
    """El proceso R terminó o se mató: el worker debe sustituirse."""


class RWorker:
    def __init__(self, memory_limit_gb: float = 16, start_timeout: float = 120) -> None:
        self.memory_limit_gb = memory_limit_gb
        self.start_timeout = start_timeout
        self.proc: subprocess.Popen[str] | None = None
        self.pid: int | None = None
        self.engine_protocol: int | None = None
        self._lines: queue.Queue[object] = queue.Queue()
        self._ids = itertools.count(1)

    # ------------------------------------------------------------------ ciclo de vida
    def start(self) -> None:
        limit = int(self.memory_limit_gb * 1024**3)

        def _limits() -> None:  # se ejecuta en el hijo antes de exec
            resource.setrlimit(resource.RLIMIT_DATA, (limit, limit))  # memoria usada, no espacio virtual (V8)

        env = {**os.environ, "R_LIBS": r_libs(), "OMP_NUM_THREADS": "1", "OPENBLAS_NUM_THREADS": "1"}
        self.proc = subprocess.Popen(
            [rscript(), "--vanilla", "-e", "omicsanalyst::oa_worker_loop()"],
            stdin=subprocess.PIPE,
            stdout=subprocess.PIPE,
            stderr=subprocess.DEVNULL,
            text=True,
            bufsize=1,
            env=env,
            preexec_fn=_limits,  # solo fija el límite de memoria del hijo antes de exec
        )
        self._lines = queue.Queue()
        threading.Thread(target=self._reader, args=(self.proc, self._lines), daemon=True).start()
        ready = self._next_message(self.start_timeout)
        if ready.get("event") != "ready":
            self.stop()
            raise EngineError(f"El worker R no arrancó: {ready}")
        self.pid = ready.get("pid")
        self.engine_protocol = ready.get("v")
        if self.engine_protocol != PROTOCOL_VERSION:
            self.stop()
            raise EngineError(
                f"El motor habla la versión {self.engine_protocol} del protocolo y oa la {PROTOCOL_VERSION}."
            )

    def stop(self) -> None:
        if self.proc and self.proc.poll() is None:
            self.proc.kill()
            self.proc.wait(timeout=10)
        self.proc = None

    def alive(self) -> bool:
        return self.proc is not None and self.proc.poll() is None

    @staticmethod
    def _reader(proc: subprocess.Popen[str], lines: queue.Queue[object]) -> None:
        assert proc.stdout is not None
        for raw in proc.stdout:
            if raw.startswith(MARK):
                lines.put(raw[len(MARK) :].strip())
        lines.put(_EOF)

    def _next_message(self, timeout: float | None) -> dict[str, Any]:
        try:
            item = self._lines.get(timeout=timeout)
        except queue.Empty:
            self.stop()
            raise WorkerDied(f"Se superó el tiempo máximo ({timeout} s); el worker R se ha detenido.") from None
        if item is _EOF:
            code = self.proc.poll() if self.proc else None
            self.proc = None
            raise WorkerDied(f"El worker R terminó de forma inesperada (código {code}).")
        assert isinstance(item, str)
        return json.loads(item)

    # ------------------------------------------------------------------ peticiones
    def call(
        self,
        fn: str,
        args: dict[str, Any],
        timeout: float | None = 3600,
        on_event: Callable[[dict[str, Any]], None] | None = None,
        total_timeout: float | None = None,
    ) -> Any:
        if not self.alive():
            raise WorkerDied("El worker R no está en marcha.")
        assert self.proc is not None and self.proc.stdin is not None
        req_id = f"r{next(self._ids)}"
        self.proc.stdin.write(json.dumps({"v": PROTOCOL_VERSION, "id": req_id, "fn": fn, "args": args}) + "\n")
        self.proc.stdin.flush()
        deadline = time.monotonic() + total_timeout if total_timeout is not None else None
        while True:
            wait = timeout
            if deadline is not None:
                remaining = deadline - time.monotonic()
                if remaining <= 0:
                    self.stop()
                    raise WorkerDied(f"Se superó el tiempo máximo ({total_timeout} s); el worker R se ha detenido.")
                wait = remaining if wait is None else min(wait, remaining)
            msg = self._next_message(wait)
            if msg.get("id") != req_id:
                continue
            if "event" in msg:
                if on_event:
                    on_event(msg)
                continue
            if not msg.get("ok"):
                raise EngineError(str(msg.get("error")))
            return msg.get("value")


class WorkerPool:
    """Pool de tamaño fijo. Los workers se arrancan al primer uso y se sustituyen si mueren o superan su tiempo."""

    def __init__(self, size: int = 2, memory_limit_gb: float = 16) -> None:
        self._idle: queue.Queue[RWorker] = queue.Queue()
        self._all: list[RWorker] = []
        for _ in range(size):
            w = RWorker(memory_limit_gb=memory_limit_gb)
            self._all.append(w)
            self._idle.put(w)

    def call(
        self,
        fn: str,
        args: dict[str, Any],
        timeout: float | None = 3600,
        on_event: Callable[[dict[str, Any]], None] | None = None,
        total_timeout: float | None = None,
    ) -> Any:
        w = self._idle.get()
        try:
            if not w.alive():
                w.start()
            return w.call(fn, args, timeout=timeout, on_event=on_event, total_timeout=total_timeout)
        except WorkerDied:
            w.stop()  # se arrancará de nuevo en la siguiente petición
            raise
        finally:
            self._idle.put(w)

    def close(self) -> None:
        for w in self._all:
            w.stop()
