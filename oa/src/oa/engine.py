"""Acceso al motor R. En T05 se sustituye por un pool de workers persistentes."""

from __future__ import annotations

import json
import os
import re
import shutil
import subprocess
import sys
from pathlib import Path

# Librería R del FW. Se puede cambiar con la variable de entorno FW_R_LIB.
DEFAULT_FW_R_LIB = Path.home() / "Projects" / "research" / ".local" / "runtimes" / "fw-r" / "4.6" / "library"


class EngineError(RuntimeError):
    """El motor R no está disponible o falló."""


def r_libs() -> str:
    """Librerías R: la del repo (`.rlib`, donde `make install-r` instala el motor) y la del FW."""
    if os.environ.get("R_LIBS"):
        return os.environ["R_LIBS"]
    repo_lib = Path(__file__).resolve().parents[3] / ".rlib"
    fw_lib = Path(os.environ.get("FW_R_LIB", str(DEFAULT_FW_R_LIB)))
    return os.pathsep.join(str(p) for p in (repo_lib, fw_lib) if p.is_dir())


def rscript() -> str:
    exe = shutil.which("Rscript")
    if exe is None:
        raise EngineError("No encuentro Rscript en el PATH.")
    return exe


def r_eval(code: str, timeout: float = 120) -> str:
    """Evalúa código R con las librerías del motor y devuelve su salida estándar."""
    env = {**os.environ, "R_LIBS": r_libs(), "OMP_NUM_THREADS": "1", "OPENBLAS_NUM_THREADS": "1"}
    proc = subprocess.run(
        [rscript(), "--vanilla", "-e", code], capture_output=True, text=True, env=env, timeout=timeout, check=False
    )
    if proc.returncode != 0:
        raise EngineError(f"El motor R falló:\n{proc.stderr.strip()}")
    return proc.stdout.strip()


_ENGINE_FN = re.compile(r"^oa_[a-z0-9_]+$")

_R_CALL = r"""
args <- jsonlite::fromJSON(file("stdin"), simplifyVector = TRUE)
res <- tryCatch(
  list(ok = TRUE, value = do.call(getExportedValue("omicsanalyst", args$fn), args$args)),
  error = function(e) list(ok = FALSE, error = conditionMessage(e))
)
cat(jsonlite::toJSON(res, auto_unbox = TRUE, null = "null", digits = NA))
"""


def _die_with_parent() -> None:
    """En el hijo, antes de exec (Linux): si muere el proceso que lo lanzó, el kernel le manda SIGKILL."""
    import ctypes
    import signal

    pr_set_pdeathsig = 1
    ctypes.CDLL(None, use_errno=True).prctl(pr_set_pdeathsig, signal.SIGKILL)


def r_call(fn: str, args: dict[str, object], timeout: float = 600, die_with_parent: bool = False) -> object:
    """Llama a una función exportada del motor con argumentos JSON (datos, nunca código) y devuelve su valor.

    Con die_with_parent (H-M14, trabajos en segundo plano; solo Linux), el R muere si muere quien lo llamó: así un
    trabajo cortado no deja un R huérfano que siga escribiendo en su carpeta."""
    if not _ENGINE_FN.fullmatch(fn):
        raise ValueError(f"Solo se pueden llamar funciones del motor (oa_*): {fn!r}")
    env = {**os.environ, "R_LIBS": r_libs(), "OMP_NUM_THREADS": "1", "OPENBLAS_NUM_THREADS": "1"}
    payload = json.dumps({"fn": fn, "args": args})
    proc = subprocess.run(
        [rscript(), "--vanilla", "-e", _R_CALL],
        input=payload,
        capture_output=True,
        text=True,
        env=env,
        timeout=timeout,
        check=False,
        preexec_fn=_die_with_parent if die_with_parent and sys.platform.startswith("linux") else None,
    )
    if proc.returncode != 0:
        raise EngineError(f"El motor R falló:\n{proc.stderr.strip()}")
    try:
        res = json.loads(proc.stdout)
    except json.JSONDecodeError as exc:
        raise EngineError(f"Respuesta del motor no válida: {proc.stdout[:500]!r}") from exc
    if not res.get("ok"):
        raise EngineError(str(res.get("error")))
    return res.get("value")
