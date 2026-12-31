"""Cronómetro del criterio 2 (SPEC): tiempo humano = desde la primera subida hasta abrir el informe, menos la unión
de los intervalos con algún cálculo en marcha (runs, importaciones e informe), aunque SM esté haciendo otra cosa.

Se guarda en `metadata/timer.json` del proyecto; el servidor es la única fuente de verdad (no el navegador).
"""

from __future__ import annotations

import json
import threading
import time
from pathlib import Path
from typing import Any

_LOCK = threading.Lock()


def _path(project: Path) -> Path:
    return project / "metadata" / "timer.json"


def _load(project: Path) -> dict[str, Any]:
    f = _path(project)
    if f.is_file():
        return json.loads(f.read_text(encoding="utf-8"))
    return {"first_upload": None, "report_opened": None, "intervals": []}


def _save(project: Path, data: dict[str, Any]) -> None:
    f = _path(project)
    f.parent.mkdir(parents=True, exist_ok=True)
    f.write_text(json.dumps(data), encoding="utf-8")


def mark_upload(project: Path, now: float | None = None) -> None:
    with _LOCK:
        data = _load(project)
        if data["first_upload"] is None:
            data["first_upload"] = time.time() if now is None else now
            _save(project, data)


def add_interval(project: Path, start: float, end: float) -> None:
    with _LOCK:
        data = _load(project)
        if data["first_upload"] is not None and data["report_opened"] is None:
            data["intervals"].append([start, end])
            _save(project, data)


def mark_report(project: Path, now: float | None = None) -> None:
    with _LOCK:
        data = _load(project)
        if data["first_upload"] is not None and data["report_opened"] is None:
            data["report_opened"] = time.time() if now is None else now
            _save(project, data)


def reset(project: Path) -> None:
    with _LOCK:
        _save(project, {"first_upload": None, "report_opened": None, "intervals": []})


def union_length(intervals: list[list[float]], lo: float, hi: float) -> float:
    """Longitud de la unión de los intervalos recortados a [lo, hi]."""
    clipped = sorted((max(a, lo), min(b, hi)) for a, b in intervals if min(b, hi) > max(a, lo))
    total = 0.0
    cur_a: float | None = None
    cur_b = 0.0
    for a, b in clipped:
        if cur_a is None or a > cur_b:
            if cur_a is not None:
                total += cur_b - cur_a
            cur_a, cur_b = a, b
        else:
            cur_b = max(cur_b, b)
    if cur_a is not None:
        total += cur_b - cur_a
    return total


def summary(project: Path, running_since: list[float] | None = None, now: float | None = None) -> dict[str, Any]:
    data = _load(project)
    start = data["first_upload"]
    if start is None:
        return {"started": False, "finished": False, "human_s": 0.0, "compute_s": 0.0, "total_s": 0.0}
    t = time.time() if now is None else now
    end = data["report_opened"] if data["report_opened"] is not None else t
    intervals = list(data["intervals"])
    if data["report_opened"] is None and running_since:
        intervals += [[s, t] for s in running_since]
    compute = union_length(intervals, start, end)
    total = end - start
    return {
        "started": True,
        "finished": data["report_opened"] is not None,
        "human_s": round(total - compute, 1),
        "compute_s": round(compute, 1),
        "total_s": round(total, 1),
        "running": bool(running_since) and data["report_opened"] is None,
    }
