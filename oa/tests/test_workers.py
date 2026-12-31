"""T05: pool de workers R persistentes."""

from __future__ import annotations

import time

import pytest

from oa.engine import EngineError
from oa.workers import PROTOCOL_VERSION, RWorker, WorkerPool


@pytest.fixture(scope="module")
def worker():
    w = RWorker(memory_limit_gb=6)
    w.start()
    yield w
    w.stop()


def test_protocol_version_matches_engine(worker: RWorker) -> None:
    assert worker.engine_protocol == PROTOCOL_VERSION
    assert worker.call("oa_styles", {})["presets"]


def test_warm_worker_answers_fast(worker: RWorker) -> None:
    worker.call("oa_modules", {})
    t0 = time.monotonic()
    worker.call("oa_modules", {"include_hidden": True})
    assert time.monotonic() - t0 < 2.0


def test_noise_on_stdout_does_not_break_protocol(worker: RWorker) -> None:
    assert worker.call("oa_worker_selftest", {"action": "noise"}) == "ok"
    assert worker.call("oa_worker_selftest", {"action": "pid"}) == worker.pid


def test_r_errors_come_back_and_worker_survives(worker: RWorker) -> None:
    with pytest.raises(EngineError, match=r"project\.yaml"):
        worker.call("oa_read_project", {"path": "/no/existe"})
    assert worker.alive()


def test_memory_limit_turns_into_error_not_crash(worker: RWorker) -> None:
    with pytest.raises(EngineError):
        worker.call("oa_worker_selftest", {"action": "alloc", "amount": 12})
    assert worker.alive()


def test_timeout_kills_and_pool_replaces_worker() -> None:
    pool = WorkerPool(size=1, memory_limit_gb=6)
    try:
        pid1 = pool.call("oa_worker_selftest", {"action": "pid"})
        with pytest.raises(EngineError, match="tiempo"):
            pool.call("oa_worker_selftest", {"action": "sleep", "amount": 30}, timeout=2)
        pid2 = pool.call("oa_worker_selftest", {"action": "pid"})
        assert pid2 != pid1
    finally:
        pool.close()


def test_crashed_worker_is_replaced() -> None:
    pool = WorkerPool(size=1, memory_limit_gb=6)
    try:
        pid1 = pool.call("oa_worker_selftest", {"action": "pid"})
        with pytest.raises(EngineError, match="terminó"):
            pool.call("oa_worker_selftest", {"action": "crash"})
        assert pool.call("oa_worker_selftest", {"action": "pid"}) != pid1
    finally:
        pool.close()


def test_progress_events_are_forwarded(worker: RWorker, tmp_path) -> None:
    from pathlib import Path

    fixtures = Path(__file__).resolve().parents[2] / "tests" / "fixtures" / "synthetic"
    proj = str(tmp_path / "p")
    worker.call("oa_project_init", {"path": proj, "organism": "mouse", "sensitivity": "internal"})
    worker.call(
        "oa_import",
        {
            "project": proj,
            "file": str(fixtures / "mixed_clinical_proteomics.csv"),
            "layer": "proteomica",
            "format": "mixed",
        },
    )
    worker.call("oa_confirm_roles", {"project": proj, "confirm_all": True})
    (Path(proj) / "recipe.yaml").write_text(
        "seed: 1\nsteps:\n  - id: a\n    module: transform_log2\n    params: {block: proteomica}\n", encoding="utf-8"
    )
    events: list[dict] = []
    run_dir = worker.call("oa_run_recipe", {"project": proj}, on_event=events.append)
    assert Path(run_dir).is_dir()
    assert [e["event"] for e in events] == ["run_start", "step_done", "run_done"]


def test_total_timeout_kills_multistep_run_and_replaces_real_worker(tmp_path) -> None:
    pool = WorkerPool(size=1, memory_limit_gb=4)
    try:
        pid1 = pool.call("oa_worker_selftest", {"action": "pid"})
        t0 = time.monotonic()
        # Simula varios pasos de 1 s: sin total_timeout, cada evento reinicia el reloj y nunca salta el límite.
        with pytest.raises(EngineError, match="tiempo"):
            pool.call("oa_worker_selftest", {"action": "sleep_steps", "amount": 6}, timeout=2.5, total_timeout=3.0)
        elapsed = time.monotonic() - t0
        assert elapsed < 5.0
        pid2 = pool.call("oa_worker_selftest", {"action": "pid"})
        assert pid2 != pid1
    finally:
        pool.close()
