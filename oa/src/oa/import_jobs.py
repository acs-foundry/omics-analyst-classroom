"""Importaciones largas en segundo plano para el MCP (H-M14, SPEC M14-2).

El broker biomédico del FW corta cada llamada a los 180 s y cierra el servidor MCP cuando lleva un rato sin uso, así
que una importación `dada2_16s` no puede vivir dentro de la llamada ni dentro del servidor. `start` la lanza como un
proceso aparte, en su propia sesión (`python -m oa.import_jobs <carpeta>`), y vuelve enseguida; el proceso llama al
motor con una carpeta de trabajo (`workdir`) en la que DADA2 deja lo hecho, muestra a muestra, y su progreso
(`progress.jsonl`). `status` lee el estado sin tocar el proceso.

Cada trabajo vive en `<proyecto>/.oa_jobs/<id>/`: `request.json` (la llamada al motor), `status.json`, `log.txt` y
`work/`. El identificador sale de los argumentos y del contenido de los ficheros que se pasan, así que la misma
importación es siempre el mismo trabajo: si ya terminó, se devuelve su resultado; si sigue en marcha, su estado; si se
cortó o falló, se relanza en la misma carpeta y el motor reutiliza lo que ya estaba hecho.
"""

from __future__ import annotations

import contextlib
import fcntl
import hashlib
import json
import os
import re
import shutil
import signal
import subprocess
import sys
import time
from collections.abc import Iterator
from datetime import UTC, datetime
from pathlib import Path
from typing import Any

from oa.engine import r_call

JOBS_DIR = ".oa_jobs"
JOB_ID = re.compile(r"^[0-9a-f]{16}$")
RUNNER_MARK = "oa.import_jobs"
LOG_TAIL = 20
FILE_ARGS = ("file", "dada2_params")  # su contenido entra en el identificador
ENGINE_TIMEOUT_S = 7 * 24 * 3600

_children: dict[int, subprocess.Popen[bytes]] = {}  # para recoger a los hijos que acaban (sin zombis)


class UnknownJob(KeyError):
    """No hay un trabajo con ese identificador en el proyecto."""


def _now() -> str:
    return datetime.now(UTC).strftime("%Y-%m-%dT%H:%M:%SZ")


def _sha_file(path: str) -> str:
    h = hashlib.sha256()
    with open(path, "rb") as fh:
        for chunk in iter(lambda: fh.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def job_id(args: dict[str, Any]) -> str:
    """Identificador estable: los argumentos de la llamada y el contenido de la tabla de runs y del YAML."""
    key = {"args": args, "files": {k: _sha_file(args[k]) for k in FILE_ARGS if k in args}}
    return hashlib.sha256(json.dumps(key, sort_keys=True).encode()).hexdigest()[:16]


def _read(path: Path) -> dict[str, Any] | None:
    try:
        return json.loads(path.read_text(encoding="utf-8"))
    except (OSError, ValueError):
        return None


def _read_status(d: Path) -> dict[str, Any] | None:
    """status.json del trabajo; None si aún no hay. Si está pero no se puede leer, error: no se relanza a ciegas."""
    st = _read(d / "status.json")
    if st is None and (d / "status.json").exists():
        raise RuntimeError(f"status.json del trabajo {d.name} está dañado: borra {d} para empezar de cero.")
    return st


def _write(path: Path, data: dict[str, Any]) -> None:
    tmp = path.with_suffix(".tmp")
    tmp.write_text(json.dumps(data, ensure_ascii=False, indent=1), encoding="utf-8")
    os.replace(tmp, path)


@contextlib.contextmanager
def _locked(d: Path) -> Iterator[None]:
    with open(d / "lock", "a") as fh:
        fcntl.flock(fh, fcntl.LOCK_EX)
        try:
            yield
        finally:
            fcntl.flock(fh, fcntl.LOCK_UN)


def _alive(pid: Any, d: Path) -> bool:
    """¿Sigue vivo el proceso del trabajo de la carpeta `d`? Un zombi, un pid reutilizado por otro programa (o por el
    runner de otro trabajo) o ninguno: no."""
    if not isinstance(pid, int) or pid <= 0:
        return False
    child = _children.get(pid)
    if child is not None:
        # Hijo propio: mientras no se recoja, su pid no puede reutilizarse. No se mira /proc/<pid>/cmdline porque
        # justo tras Popen (execve aún sin fijar los argumentos) puede salir vacío y el trabajo pasaría por parado.
        if child.poll() is None:
            return True
        _children.pop(pid, None)
        return False
    try:
        os.kill(pid, 0)
    except ProcessLookupError:
        return False
    except PermissionError:
        pass
    proc = Path(f"/proc/{pid}")
    if proc.is_dir():
        try:
            cmd = (proc / "cmdline").read_bytes()
            if RUNNER_MARK.encode() not in cmd or str(d).encode() not in cmd:
                return False
            state = (proc / "stat").read_text().rsplit(")", 1)[1].split()[0]
            return state != "Z"
        except (OSError, IndexError):
            return False
    return True


def _kill_leftovers(pgid: Any) -> None:
    """Antes de relanzar: si del intento anterior queda algún proceso del motor en su grupo (por ejemplo el R de
    r_call cuando solo se mató al runner), se termina, para que dos intentos no escriban a la vez en work/. Solo se
    tocan procesos de ese grupo que sean del motor o del runner."""
    if not isinstance(pgid, int) or pgid <= 0 or not Path("/proc").is_dir():
        return
    for proc in Path("/proc").iterdir():
        if not proc.name.isdigit():
            continue
        try:
            stat = (proc / "stat").read_text().rsplit(")", 1)[1].split()
            if int(stat[2]) != pgid:
                continue
            cmd = (proc / "cmdline").read_bytes()
            if RUNNER_MARK.encode() in cmd or b"omicsanalyst" in cmd:
                os.kill(int(proc.name), signal.SIGKILL)
        except (OSError, IndexError, ValueError):
            continue


def _job_dir(project: Path, job: str) -> Path:
    if not JOB_ID.fullmatch(job or ""):
        raise UnknownJob(f"Trabajo no válido: {job!r} (16 caracteres hexadecimales, como lo da import_file).")
    d = project / JOBS_DIR / job
    if not (d / "status.json").is_file():
        raise UnknownJob(f"No hay ningún trabajo {job} en este proyecto (import_status sin job los lista).")
    return d


def existing(project: Path, args: dict[str, Any]) -> dict[str, Any] | None:
    """Estado de esta misma importación si ya terminó o sigue en marcha; si no (nueva, cortada o fallida), None."""
    jid = job_id(args)
    d = project / JOBS_DIR / jid
    st = _read_status(d)
    if st and (st.get("state") == "done" or (st.get("state") == "running" and _alive(st.get("pid"), d))):
        return status(project, jid)
    return None


def start(project: Path, args: dict[str, Any]) -> dict[str, Any]:
    """Lanza (o relanza) la importación en segundo plano y devuelve su estado; no espera a que acabe."""
    jid = job_id(args)
    d = project / JOBS_DIR / jid
    d.mkdir(parents=True, exist_ok=True)
    with _locked(d):
        st = _read_status(d)
        if st and (st.get("state") == "done" or (st.get("state") == "running" and _alive(st.get("pid"), d))):
            return status(project, jid)
        if st:
            _kill_leftovers(st.get("pid"))
        attempt = int((st or {}).get("attempt", 0)) + 1
        _write(d / "request.json", {"fn": "oa_import", "args": args})
        with open(d / "log.txt", "a", encoding="utf-8") as log:
            log.write(f"[{_now()}] intento {attempt}\n")
            log.flush()
            proc = subprocess.Popen(
                [sys.executable, "-m", RUNNER_MARK, str(d)],
                stdin=subprocess.DEVNULL,
                stdout=log,
                stderr=subprocess.STDOUT,
                start_new_session=True,
                close_fds=True,
            )
        _children[proc.pid] = proc
        _write(
            d / "status.json",
            {"job": jid, "state": "running", "pid": proc.pid, "attempt": attempt, "started": _now(), "finished": None},
        )
    return status(project, jid)


def _progress(work: Path) -> tuple[dict[str, dict[str, int]], dict[str, Any] | None]:
    per_stage: dict[str, dict[str, int]] = {}
    last = None
    f = work / "progress.jsonl"
    if not f.is_file():
        return per_stage, last
    for line in f.read_text(encoding="utf-8").splitlines():
        try:
            ev = json.loads(line)
            stage = ev["stage"]
            done, total = int(ev.get("done", 0)), int(ev.get("total", 0))
        except (ValueError, TypeError, KeyError):
            continue
        if not isinstance(stage, str):
            continue
        prev = per_stage.get(stage, {"done": 0, "total": 0})
        per_stage[stage] = {"done": max(prev["done"], done), "total": total}
        last = ev
    return per_stage, last


def _elapsed(st: dict[str, Any]) -> int | None:
    def parse(x: Any) -> float | None:
        try:
            return datetime.strptime(x, "%Y-%m-%dT%H:%M:%SZ").replace(tzinfo=UTC).timestamp()
        except (TypeError, ValueError):
            return None

    t0 = parse(st.get("started"))
    t1 = parse(st.get("finished")) or time.time()
    return None if t0 is None else max(0, round(t1 - t0))


def status(project: Path, job: str) -> dict[str, Any]:
    """Estado de un trabajo: running, done, failed o stopped (el proceso ya no está y no terminó)."""
    d = _job_dir(project, job)
    st = _read(d / "status.json") or {}
    state = st.get("state", "stopped")
    if state == "running" and not _alive(st.get("pid"), d):
        state = "stopped"
    progress, last = _progress(d / "work")
    log_file = d / "log.txt"
    log = log_file.read_text(encoding="utf-8", errors="replace").splitlines() if log_file.is_file() else []
    out: dict[str, Any] = {
        "job": job,
        "state": state,
        "attempt": st.get("attempt", 1),
        "started": st.get("started"),
        "finished": st.get("finished"),
        "elapsed_s": _elapsed(st),
        "progress": progress,
        "last_event": last,
        "log_tail": log[-LOG_TAIL:],
    }
    if state == "done":
        out["result"] = st.get("result")
        out["next"] = "Importación terminada: el bloque ya está en el proyecto."
    elif state == "failed":
        out["error"] = st.get("error")
        out["next"] = "Falló: corrige la causa y vuelve a llamar a import_file; lo ya hecho se reutiliza si sirve."
    elif state == "stopped":
        out["next"] = "El proceso se cortó: vuelve a llamar a import_file con los mismos argumentos para reanudarlo."
    else:
        out["next"] = f"Sigue en segundo plano: consulta import_status(project, job='{job}') cada minuto o dos."
    return out


def list_jobs(project: Path) -> list[dict[str, Any]]:
    root = project / JOBS_DIR
    if not root.is_dir():
        return []
    out = []
    for d in sorted(root.iterdir()):
        if JOB_ID.fullmatch(d.name) and (d / "status.json").is_file():
            st = status(project, d.name)
            out.append({k: st[k] for k in ("job", "state", "started", "finished", "elapsed_s")})
    return out


def _clean_work(work: Path) -> None:
    """Tras acabar bien: fuera las lecturas filtradas y los pasos guardados; queda el progreso."""
    if not work.is_dir():
        return
    for p in work.iterdir():
        if p.name == "progress.jsonl":
            continue
        if p.is_dir():
            shutil.rmtree(p, ignore_errors=True)
        else:
            p.unlink(missing_ok=True)


def run(d: Path) -> int:
    """Cuerpo del proceso en segundo plano: llama al motor y deja el resultado o el error en status.json."""
    req = _read(d / "request.json") or {}
    args = dict(req.get("args") or {})
    work = d / "work"
    args["workdir"] = str(work)
    (work / "progress.jsonl").unlink(missing_ok=True)  # el progreso es el de este intento (lo reutilizado: reused)
    with _locked(d):
        st = _read(d / "status.json") or {}
        st.update(state="running", pid=os.getpid())
        _write(d / "status.json", st)
    print(f"[{_now()}] empieza {req.get('fn')} (pid {os.getpid()})", flush=True)
    try:
        res = r_call(str(req.get("fn", "oa_import")), args, timeout=ENGINE_TIMEOUT_S, die_with_parent=True)
    except Exception as exc:
        print(f"[{_now()}] falla: {exc}", flush=True)
        with _locked(d):
            st = _read(d / "status.json") or {}
            st.update(state="failed", error=str(exc), finished=_now())
            _write(d / "status.json", st)
        return 1
    _clean_work(work)
    print(f"[{_now()}] termina", flush=True)
    with _locked(d):
        st = _read(d / "status.json") or {}
        st.update(state="done", result=res, finished=_now())
        _write(d / "status.json", st)
    return 0


if __name__ == "__main__":
    sys.exit(run(Path(sys.argv[1])))
