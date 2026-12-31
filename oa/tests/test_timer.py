"""Cronómetro del criterio 2: tiempo humano = total menos la unión de los intervalos de cálculo."""

from pathlib import Path

from oa import timer


def test_union_of_overlapping_intervals() -> None:
    assert timer.union_length([[0, 10], [5, 15], [20, 25]], 0, 100) == 20
    assert timer.union_length([[0, 10], [5, 15]], 8, 12) == 4
    assert timer.union_length([], 0, 10) == 0


def test_human_time_excludes_compute_and_stops_at_report(tmp_path: Path) -> None:
    timer.mark_upload(tmp_path, now=100.0)
    timer.mark_upload(tmp_path, now=150.0)  # solo cuenta la primera subida
    timer.add_interval(tmp_path, 110.0, 130.0)
    timer.add_interval(tmp_path, 120.0, 140.0)  # solapa con el anterior
    s = timer.summary(tmp_path, now=200.0)
    assert s["total_s"] == 100.0 and s["compute_s"] == 30.0 and s["human_s"] == 70.0 and not s["finished"]
    live = timer.summary(tmp_path, running_since=[190.0], now=200.0)
    assert live["compute_s"] == 40.0 and live["running"]
    timer.mark_report(tmp_path, now=250.0)
    timer.add_interval(tmp_path, 260.0, 300.0)  # después del informe ya no cuenta
    s = timer.summary(tmp_path, now=1000.0)
    assert s["finished"] and s["total_s"] == 150.0 and s["human_s"] == 120.0
    timer.reset(tmp_path)
    assert not timer.summary(tmp_path)["started"]
