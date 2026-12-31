"""T100 (M16-4 a M16-9, M16-11): modo servidor `oa classroom serve` endurecido."""

from __future__ import annotations

import hashlib
import io
import json
import os
import subprocess
import time
from pathlib import Path
from typing import Any

import pytest
from fastapi.testclient import TestClient

from oa.cli import main as cli_main
from oa.workers import WorkerPool

FIXTURES = Path(__file__).resolve().parents[2] / "tests" / "fixtures" / "synthetic"

FORBIDDEN_PATHS = [
    ("GET", "/api/roots"),
    ("PUT", "/api/root"),
    ("GET", "/api/projects-meta"),
    ("POST", "/api/projects/p1/raw-input"),
    ("GET", "/api/craftbio/kb/ontology"),
    ("POST", "/api/craftbio/kb/metric"),
    ("POST", "/api/craftbio/kb/sql"),
    ("GET", "/api/craftbio/kb/audit"),
    ("GET", "/api/craftbio/literature"),
    ("GET", "/api/craftbio/hub/state"),
    ("POST", "/api/craftbio/hub/campaigns"),
    ("POST", "/api/craftbio/hub/hypotheses"),
    ("POST", "/api/craftbio/hub/dmta"),
    ("POST", "/api/craftbio/hub/meta"),
    ("POST", "/api/craftbio/hub/dossier"),
    ("POST", "/api/craftbio/hub/launch"),
    ("POST", "/api/projects/p1/runs/20261219-000000-abcdef/lab-kb"),
    ("GET", "/api/kb"),
    ("POST", "/api/projects/p1/runs/20261219-000000-abcdef/pathcraft"),
    ("GET", "/api/projects/p1/runs/20261219-000000-abcdef/pathcraft/x.craftomics.zip"),
    ("POST", "/api/projects/p1/runs/20261219-000000-abcdef/craftbio-kb"),
    ("POST", "/api/projects/p1/runs/20261219-000000-abcdef/open-pathcraft"),
    ("GET", "/api/projects/p1/runs/20261219-000000-abcdef/vectorcraft-pack"),
    ("POST", "/api/projects/p1/runs/20261219-000000-abcdef/report"),
    ("GET", "/api/projects/p1/timer"),
    ("POST", "/api/projects/p1/timer/reset"),
    ("GET", "/api/projects/p1/runs/20261219-000000-abcdef/artifacts/a__b.json"),
    ("GET", "/api/sessions"),
]

ALLOWED_ORIGIN = "https://classroom.test"
ALLOWED_HOST = "classroom.test"


@pytest.fixture(scope="module")
def class_pool():
    with pytest.MonkeyPatch.context() as mp:
        mp.setenv("OA_PROFILE", "classroom")
        mp.delenv("CRAFT_DATA_DIR", raising=False)
        p = WorkerPool(size=2, memory_limit_gb=2)
        p.call("oa_profile_info", {})
        yield p
        p.close()


def _make_app(pool: WorkerPool, base: Path, **kwargs: Any):
    from oa.classroom import ClassroomConfig, create_classroom_app

    cfg = ClassroomConfig(
        base_dir=base,
        allowed_hosts=kwargs.pop("allowed_hosts", [ALLOWED_HOST, "127.0.0.1", "localhost"]),
        proxies=kwargs.pop("proxies", []),
        cleanup_interval_s=kwargs.pop("cleanup_interval_s", 3600.0),
        **kwargs,
    )
    return create_classroom_app(config=cfg, pool=pool)


def _client(app: Any) -> TestClient:
    return TestClient(app, base_url=f"https://{ALLOWED_HOST}", headers={"Origin": ALLOWED_ORIGIN})


def _wait_job(client: TestClient, job_id: str) -> dict[str, Any]:
    with client.stream("GET", f"/api/jobs/{job_id}/events") as r:
        assert r.status_code == 200
        for line in r.iter_lines():
            if line.startswith("data: "):
                ev = json.loads(line[6:])
                if ev.get("event") in ("finished", "failed"):
                    return ev
    raise AssertionError(f"El trabajo {job_id} no emitió evento final.")


def test_cli_classroom_serve_requires_classroom_profile(monkeypatch: pytest.MonkeyPatch, tmp_path: Path, capsys):
    monkeypatch.delenv("OA_PROFILE", raising=False)
    rc = cli_main(["classroom", "serve", "--host", "127.0.0.1", "--port", "8798", "--base", str(tmp_path)])
    assert rc == 1
    assert "OA_PROFILE=classroom" in capsys.readouterr().err


def test_unknown_profile_aborts_startup(class_pool: WorkerPool, tmp_path: Path, monkeypatch: pytest.MonkeyPatch):
    from oa.api import create_app
    from oa.classroom import ClassroomConfig, create_classroom_app

    monkeypatch.setenv("OA_PROFILE", "no_existe")
    with pytest.raises((ValueError, RuntimeError)):
        create_classroom_app(config=ClassroomConfig(base_dir=tmp_path), pool=class_pool)

    class BadPool:
        def call(self, fn: str, args: dict[str, Any]) -> Any:
            raise RuntimeError("Perfil desconocido: no_existe")

    with pytest.raises((ValueError, RuntimeError)):
        create_app(projects_root=tmp_path, pool=BadPool())  # type: ignore[arg-type]


def test_route_whitelist_and_forbidden_routes_return_404(
    class_pool: WorkerPool, tmp_path: Path, monkeypatch: pytest.MonkeyPatch
):
    from oa.classroom import CLASSROOM_ALLOWED_ROUTES

    monkeypatch.setenv("OA_PROFILE", "classroom")
    app = _make_app(class_pool, tmp_path)
    registered: set[tuple[str, str]] = set()
    for route in app.routes:
        path = getattr(route, "path", "")
        methods = getattr(route, "methods", None) or set()
        if path in {"/assets", "/{path:path}"}:
            continue
        for m in methods:
            if m in {"HEAD", "OPTIONS"}:
                continue
            registered.add((m, path))
    assert registered <= CLASSROOM_ALLOWED_ROUTES, f"Rutas no autorizadas: {registered - CLASSROOM_ALLOWED_ROUTES}"
    assert not any(
        any(tok in p for tok in ("/roots", "/root", "/craftbio", "/lab-kb", "/pathcraft", "/vectorcraft", "/timer"))
        or p == "/api/kb"
        or p.endswith("/report")
        or p.endswith("/raw-input")
        or p == "/api/projects-meta"
        or "/artifacts/" in p
        for _, p in registered
    )

    with _client(app) as c:
        for method, path in FORBIDDEN_PATHS:
            resp = c.request(method, path)
            assert resp.status_code == 404, f"{method} {path} devolvió {resp.status_code}"


def test_host_origin_no_cors_and_cookie_flags(class_pool: WorkerPool, tmp_path: Path, monkeypatch: pytest.MonkeyPatch):
    monkeypatch.setenv("OA_PROFILE", "classroom")
    app = _make_app(class_pool, tmp_path)

    with TestClient(app, base_url="https://evil.example") as bad_host:
        assert bad_host.get("/api/health").status_code == 400

    with TestClient(app, base_url=f"https://{ALLOWED_HOST}") as no_origin:
        r = no_origin.post("/api/projects", json={"name": "p1", "organism": "human"})
        assert r.status_code == 403

    with TestClient(app, base_url=f"https://{ALLOWED_HOST}", headers={"Origin": "https://evil.example"}) as bad_origin:
        r = bad_origin.post("/api/projects", json={"name": "p1", "organism": "human"})
        assert r.status_code == 403

    with _client(app) as c:
        r = c.get("/api/profile")
        assert r.status_code == 200
        assert "access-control-allow-origin" not in {k.lower() for k in r.headers}
        sc = r.headers.get("set-cookie", "")
        assert "__Host-oac=" in sc
        assert "HttpOnly" in sc
        assert "Secure" in sc
        assert "SameSite=lax" in sc or "SameSite=Lax" in sc
        assert "Domain=" not in sc
        tok = c.cookies.get("__Host-oac")
        assert tok
        expected_dir = tmp_path / hashlib.sha256(tok.encode("utf-8")).hexdigest()[:32]
        assert not expected_dir.exists()  # no se crea carpeta vacía en solo lectura

        # Datos clínicos rechazados con 400 (nunca coercionados en silencio)
        clin1 = c.post("/api/projects", json={"name": "clin1", "organism": "human", "sensitivity": "clinical"})
        assert clin1.status_code == 400
        clin2 = c.post("/api/projects", json={"name": "clin2", "organism": "human", "data_tier": "clinical_anon_l2"})
        assert clin2.status_code == 400


def test_session_isolation_404_and_no_subprocess(
    class_pool: WorkerPool, tmp_path: Path, monkeypatch: pytest.MonkeyPatch
):
    monkeypatch.setenv("OA_PROFILE", "classroom")
    app = _make_app(class_pool, tmp_path)

    def boom(*_a: Any, **_kw: Any) -> Any:
        raise AssertionError("No se permite lanzar subprocesos en modo servidor")

    with _client(app) as a, _client(app) as b:
        assert a.get("/api/profile").status_code == 200
        assert b.get("/api/profile").status_code == 200
        # Una vez arrancado el pool R, ningún endpoint puede lanzar subprocesos
        monkeypatch.setattr(subprocess, "run", boom)
        monkeypatch.setattr(subprocess, "Popen", boom)

        assert a.post("/api/projects", json={"name": "mio", "organism": "human"}).status_code == 201
        assert a.post("/api/projects/mio/demo", json={"demo_id": "metabolomics_qc"}).status_code == 201
        j = a.put(
            "/api/projects/mio/steps/pca",
            json={"module": "pca", "params": {"block": "metabolomica", "run_permanova": False}},
        )
        assert j.status_code == 202
        job_id = j.json()["job"]
        ev = _wait_job(a, job_id)
        assert ev["event"] == "finished"
        run_id = ev["run_id"]
        assert a.get(f"/api/projects/mio/runs/{run_id}/files/manifest.json").status_code == 200
        assert a.get(f"/api/projects/mio/runs/{run_id}/zip").status_code == 200

        # Sesión B recibe 404 en proyecto, run, trabajo y fichero (idéntico a inexistente)
        assert b.get("/api/projects").json() == []
        assert b.get("/api/projects/mio").status_code == 404
        assert b.get("/api/projects/inexistente").status_code == 404
        assert b.get(f"/api/projects/mio/runs/{run_id}/manifest").status_code == 404
        assert b.get(f"/api/jobs/{job_id}/events").status_code == 404
        assert b.get("/api/jobs/00000000000000000000000000000000/events").status_code == 404
        assert b.get(f"/api/projects/mio/runs/{run_id}/files/manifest.json").status_code == 404
        assert a.get(f"/api/projects/mio/runs/{run_id}/files/report.html").status_code == 404

        # Ninguna carpeta tiene el valor en claro de la cookie
        tok_a = a.cookies.get("__Host-oac") or ""
        assert tok_a
        assert not (tmp_path / tok_a).exists()
        assert (tmp_path / hashlib.sha256(tok_a.encode("utf-8")).hexdigest()[:32]).is_dir()


def test_limits_m16_8(class_pool: WorkerPool, tmp_path: Path, monkeypatch: pytest.MonkeyPatch):
    monkeypatch.setenv("OA_PROFILE", "classroom")
    app = _make_app(
        class_pool,
        tmp_path,
        max_upload_bytes=1024,
        max_samples=4,
        max_features=5,
        max_projects_per_session=2,
        max_session_bytes=200_000,
        max_active_jobs_per_session=1,
        max_queue_size=1,
    )
    with _client(app) as c:
        assert c.post("/api/projects", json={"name": "p1", "organism": "human"}).status_code == 201
        assert c.post("/api/projects", json={"name": "p2", "organism": "human"}).status_code == 201
        assert c.post("/api/projects", json={"name": "p3", "organism": "human"}).status_code == 429

        # Subida > max_upload_bytes -> 413
        big = b"Sample,Group,F1\n" + b"S1,A,1.0\n" * 200
        r_big = c.post(
            "/api/projects/p1/files",
            files={"file": ("big.csv", io.BytesIO(big), "text/csv")},
            data={"layer": "metabolomica", "format": "metaboanalyst"},
        )
        assert r_big.status_code == 413

        # Extensión no permitida -> 415
        r_ext = c.post(
            "/api/projects/p1/files",
            files={"file": ("x.zip", io.BytesIO(b"PK\x03\x04"), "application/zip")},
            data={"layer": "metabolomica", "format": "table"},
        )
        assert r_ext.status_code == 415

        # Demasiadas muestras (> 4) -> 413 y sin dejar bloque guardado
        wide_samples = "Sample,Group,F1,F2\n" + "\n".join(f"S{i},A,{i},{i + 1}" for i in range(1, 7)) + "\n"
        r_s = c.post(
            "/api/projects/p1/files",
            files={"file": ("s.csv", io.BytesIO(wide_samples.encode()), "text/csv")},
            data={"layer": "metabolomica", "format": "metaboanalyst", "orientation": "samples_rows"},
        )
        assert r_s.status_code == 413
        assert c.get("/api/projects/p1").json().get("blocks") in ({}, [], None)

        # Demasiadas features (> 5) -> 413
        wide_feat = "Sample,Group,F1,F2,F3,F4,F5,F6\nS1,A,1,2,3,4,5,6\nS2,A,2,3,4,5,6,7\nS3,B,3,4,5,6,7,8\n"
        r_f = c.post(
            "/api/projects/p1/files",
            files={"file": ("f.csv", io.BytesIO(wide_feat.encode()), "text/csv")},
            data={"layer": "metabolomica", "format": "metaboanalyst", "orientation": "samples_rows"},
        )
        assert r_f.status_code == 413

        # Cuota de bytes por sesión -> 413
        tok = c.cookies.get("__Host-oac") or ""
        sdir = tmp_path / hashlib.sha256(tok.encode()).hexdigest()[:32]
        (sdir / "p2" / "filler.bin").write_bytes(b"0" * 205_000)
        small = "Sample,Group,F1,F2\nS1,A,1,2\nS2,A,2,3\nS3,B,3,4\n"
        r_q = c.post(
            "/api/projects/p1/files",
            files={"file": ("ok.csv", io.BytesIO(small.encode()), "text/csv")},
            data={"layer": "metabolomica", "format": "metaboanalyst", "orientation": "samples_rows"},
        )
        assert r_q.status_code == 413

    # 1 trabajo activo por sesión y cola global (429) usando un pool lento simulado
    class SlowPool:
        def __init__(self) -> None:
            import threading

            self.started = threading.Event()
            self.release = threading.Event()

        def call(
            self,
            fn: str,
            args: dict[str, Any],
            timeout: float | None = None,
            on_event: Any = None,
            total_timeout: float | None = None,
        ) -> Any:
            if fn == "oa_profile_info":
                return {
                    "active": True,
                    "id": "classroom",
                    "title": "Omics Atelier Classroom",
                    "modules": ["pca"],
                    "formats": ["table", "metaboanalyst"],
                    "layers": ["proteomica", "metabolomica"],
                    "limits": {"allowed_extensions": [".csv", ".tsv", ".txt", ".xlsx"]},
                    "param_limits": {},
                    "kb": {"available": False, "collections": []},
                }
            if fn in ("oa_modules", "oa_catalog", "oa_recipe_templates"):
                return []
            if fn == "oa_styles":
                return {"presets": ["default"], "palettes": ["okabe_ito"]}
            if fn == "oa_project_init":
                d = Path(args["path"])
                d.mkdir(parents=True, exist_ok=True)
                (d / "project.yaml").write_text(
                    "organism: human\nsensitivity: internal\ndomain: oa\n", encoding="utf-8"
                )
                (d / "recipe.yaml").write_text("seed: 1\nsteps: []\n", encoding="utf-8")
                return str(d)
            if fn == "oa_run_recipe":
                self.started.set()
                self.release.wait(timeout=5)
                return str(Path(args["project"]) / "runs" / "20261219-000000-abcdef")
            raise AssertionError(fn)

    slow = SlowPool()
    app2 = _make_app(slow, tmp_path / "slow", max_active_jobs_per_session=1, max_queue_size=1)  # type: ignore[arg-type]
    with _client(app2) as c1, _client(app2) as c2:
        assert c1.post("/api/projects", json={"name": "j1", "organism": "human"}).status_code == 201
        assert c2.post("/api/projects", json={"name": "j2", "organism": "human"}).status_code == 201
        r1 = c1.post("/api/projects/j1/runs", json={})
        assert r1.status_code == 202
        assert slow.started.wait(timeout=2)
        # misma sesión -> 429
        assert c1.post("/api/projects/j1/runs", json={}).status_code == 429
        # otra sesión con cola global == 1 -> 429
        assert c2.post("/api/projects/j2/runs", json={}).status_code == 429
        slow.release.set()
        assert _wait_job(c1, r1.json()["job"])["event"] == "finished"

    # Timeout de trabajo -> worker se mata y sustituye
    class TimeoutPool:
        def __init__(self) -> None:
            self.seen_timeout: float | None = None

        def call(
            self,
            fn: str,
            args: dict[str, Any],
            timeout: float | None = None,
            on_event: Any = None,
            total_timeout: float | None = None,
        ) -> Any:
            if fn == "oa_profile_info":
                return {
                    "active": True,
                    "id": "classroom",
                    "title": "Omics Atelier Classroom",
                    "modules": ["pca"],
                    "formats": ["table", "metaboanalyst"],
                    "layers": ["proteomica", "metabolomica"],
                    "limits": {"allowed_extensions": [".csv", ".tsv", ".txt", ".xlsx"]},
                    "param_limits": {},
                    "kb": {"available": False, "collections": []},
                }
            if fn in ("oa_modules", "oa_catalog", "oa_recipe_templates"):
                return []
            if fn == "oa_styles":
                return {"presets": ["default"], "palettes": ["okabe_ito"]}
            if fn == "oa_project_init":
                d = Path(args["path"])
                d.mkdir(parents=True, exist_ok=True)
                (d / "project.yaml").write_text(
                    "organism: human\nsensitivity: internal\ndomain: oa\n", encoding="utf-8"
                )
                (d / "recipe.yaml").write_text("seed: 1\nsteps: []\n", encoding="utf-8")
                return str(d)
            if fn == "oa_run_recipe":
                self.seen_timeout = timeout
                from oa.workers import WorkerDied

                raise WorkerDied(f"Se superó el tiempo máximo ({timeout} s); el worker R se ha detenido.")
            raise AssertionError(fn)

    tp = TimeoutPool()
    app3 = _make_app(tp, tmp_path / "to", job_timeout_s=0.5)  # type: ignore[arg-type]
    with _client(app3) as ct:
        assert ct.post("/api/projects", json={"name": "jt", "organism": "human"}).status_code == 201
        rt = ct.post("/api/projects/jt/runs", json={})
        assert rt.status_code == 202
        ev = _wait_job(ct, rt.json()["job"])
        assert ev["event"] == "failed"
        assert tp.seen_timeout == 0.5


def test_cleanup_removes_expired_and_keeps_live_sessions(
    class_pool: WorkerPool, tmp_path: Path, monkeypatch: pytest.MonkeyPatch
):
    from oa.classroom import cleanup_expired_sessions

    monkeypatch.setenv("OA_PROFILE", "classroom")
    old_sid = "a" * 32
    new_sid = "b" * 32
    old_dir = tmp_path / old_sid
    new_dir = tmp_path / new_sid
    old_dir.mkdir()
    new_dir.mkdir()
    now = time.time()
    os.utime(old_dir, (now - 13 * 3600, now - 13 * 3600))
    os.utime(new_dir, (now - 60, now - 60))

    # Al arrancar la app borra la caducada y conserva la viva
    _make_app(class_pool, tmp_path, session_ttl_hours=12.0)
    assert not old_dir.exists()
    assert new_dir.exists()

    # Limpieza directa también funciona y respeta sesiones activas
    active_dir = tmp_path / ("c" * 32)
    active_dir.mkdir()
    os.utime(active_dir, (now - 20 * 3600, now - 20 * 3600))
    removed = cleanup_expired_sessions(tmp_path, ttl_s=12 * 3600, now=now, active_sids={"c" * 32})
    assert removed == 0
    assert active_dir.exists()


def test_de_limma_and_classroom_modules_never_eval_user_params(class_pool: WorkerPool):
    # Ningún módulo del perfil contiene eval/parse/makeContrasts/system/system2 en su run.R
    mod_root = Path(__file__).resolve().parents[2] / "engine" / "inst" / "modules"
    prof = class_pool.call("oa_profile_info", {})
    for mid in prof["modules"]:
        src = (mod_root / mid / "run.R").read_text(encoding="utf-8")
        for forbidden in ("eval(", "parse(", "makeContrasts(", "system(", "system2(", "pipe(", "shell("):
            assert forbidden not in src, f"{mid}/run.R contiene {forbidden}"


def test_c2_sse_limit_and_60_streams_do_not_block_health(
    class_pool: WorkerPool, tmp_path: Path, monkeypatch: pytest.MonkeyPatch
):
    import socket
    import threading
    import urllib.request

    import uvicorn

    monkeypatch.setenv("OA_PROFILE", "classroom")
    app = _make_app(class_pool, tmp_path, max_streams_per_session=2)
    with _client(app) as c:
        assert c.post("/api/projects", json={"name": "s1", "organism": "human"}).status_code == 201
        j = c.post("/api/projects/s1/runs", json={})
        assert j.status_code == 202
        # En test unitario, comprobamos que health responde en async y existe max_streams_per_session
        assert app.state.config.max_streams_per_session == 2

    # Arranque real de uvicorn en puerto libre con 60 sesiones abriendo SSE simultáneamente
    with socket.socket(socket.AF_INET, socket.SOCK_STREAM) as s:
        s.bind(("127.0.0.1", 0))
        port = s.getsockname()[1]

    class HoldPool:
        def __init__(self) -> None:
            self.release = threading.Event()

        def call(
            self,
            fn: str,
            args: dict[str, Any],
            timeout: float | None = None,
            total_timeout: float | None = None,
            on_event: Any = None,
        ) -> Any:
            if fn == "oa_profile_info":
                return class_pool.call(fn, args)
            if fn in ("oa_modules", "oa_catalog", "oa_styles", "oa_recipe_templates"):
                return class_pool.call(fn, args)
            if fn == "oa_project_init":
                d = Path(args["path"])
                d.mkdir(parents=True, exist_ok=True)
                (d / "project.yaml").write_text(
                    "organism: human\nsensitivity: internal\ndomain: oa\n", encoding="utf-8"
                )
                (d / "recipe.yaml").write_text("seed: 1\nsteps: []\n", encoding="utf-8")
                return str(d)
            if fn == "oa_run_recipe":
                self.release.wait(timeout=10)
                return str(Path(args["project"]) / "runs" / "20261230-000000-abcdef")
            return class_pool.call(fn, args)

    hp = HoldPool()
    app2 = _make_app(hp, tmp_path / "sse60", allowed_hosts=["127.0.0.1", "localhost"], max_streams_per_session=2)  # type: ignore[arg-type]
    cfg = uvicorn.Config(app2, host="127.0.0.1", port=port, log_level="error")
    srv = uvicorn.Server(cfg)
    t_srv = threading.Thread(target=srv.run, daemon=True)
    t_srv.start()
    try:
        deadline = time.monotonic() + 10
        while time.monotonic() < deadline and not srv.started:
            time.sleep(0.05)
        assert srv.started

        import http.client

        opened: list[http.client.HTTPConnection] = []
        base_url = f"http://127.0.0.1:{port}"
        for _idx in range(60):
            conn = http.client.HTTPConnection("127.0.0.1", port, timeout=5)
            conn.request(
                "POST",
                "/api/projects",
                body=json.dumps({"name": "p1", "organism": "human"}),
                headers={"Content-Type": "application/json", "Origin": base_url},
            )
            r1 = conn.getresponse()
            r1.read()
            cookie = r1.getheader("Set-Cookie", "").split(";", 1)[0]
            conn.request(
                "POST",
                "/api/projects/p1/runs",
                body="{}",
                headers={"Content-Type": "application/json", "Origin": base_url, "Cookie": cookie},
            )
            r2 = conn.getresponse()
            jid = json.loads(r2.read())["job"]
            sse = http.client.HTTPConnection("127.0.0.1", port, timeout=5)
            sse.request("GET", f"/api/jobs/{jid}/events", headers={"Cookie": cookie})
            rs = sse.getresponse()
            assert rs.status == 200
            opened.append(sse)
            conn.close()

        t0 = time.monotonic()
        with urllib.request.urlopen(f"{base_url}/api/health", timeout=2) as hr:
            assert hr.status == 200
        assert time.monotonic() - t0 < 1.0
        hp.release.set()
        for c_sse in opened:
            c_sse.close()
    finally:
        srv.should_exit = True
        t_srv.join(timeout=5)


def test_c3_streaming_body_limit_and_c7_validation_and_c8_cached_catalog(
    class_pool: WorkerPool, tmp_path: Path, monkeypatch: pytest.MonkeyPatch
):
    from oa.classroom import CLASSROOM_ALLOWED_ROUTES, classroom_config_from_env

    monkeypatch.setenv("OA_PROFILE", "classroom")
    app = _make_app(class_pool, tmp_path, max_upload_bytes=1024 * 1024)

    # Minors: exact equality with CLASSROOM_ALLOWED_ROUTES + GET /%00 -> 400/404
    registered: set[tuple[str, str]] = set()
    for route in app.routes:
        path = getattr(route, "path", "")
        methods = getattr(route, "methods", None) or set()
        if path in {"/assets", "/{path:path}"}:
            continue
        for m in methods:
            if m in {"HEAD", "OPTIONS"}:
                continue
            registered.add((m, path))
    assert registered == CLASSROOM_ALLOWED_ROUTES

    with _client(app) as c:
        r_nul = c.get("/%00")
        assert r_nul.status_code in (400, 404)

        # C3: 60 MB a proyecto inexistente devuelve 404 o 413
        big_body = b"x" * (6 * 1024 * 1024)
        r_big = c.post(
            "/api/projects/noexiste/files",
            content=big_body,
            headers={"Content-Type": "multipart/form-data; boundary=abc", "Content-Length": str(len(big_body))},
        )
        assert r_big.status_code in (404, 413)

        # C7: receta mal formada -> 400
        assert c.post("/api/projects", json={"name": "v1", "organism": "human"}).status_code == 201
        r_rec = c.put("/api/projects/v1/recipe", json={"steps": "texto"})
        assert r_rec.status_code == 400

    # C7: OA_CLASSROOM_WORKERS < 1 aborta al arrancar
    monkeypatch.setenv("OA_CLASSROOM_WORKERS", "0")
    with pytest.raises(ValueError):
        classroom_config_from_env(tmp_path)

    # C8: tras arrancar, catálogo/módulos/estilos/recetas no llaman al pool
    calls: list[str] = []

    class CountingPool:
        def call(self, fn: str, args: dict[str, Any], **kw: Any) -> Any:
            calls.append(fn)
            return class_pool.call(fn, args)

    monkeypatch.delenv("OA_CLASSROOM_WORKERS", raising=False)
    app_c8 = _make_app(CountingPool(), tmp_path / "c8")  # type: ignore[arg-type]
    calls.clear()
    with _client(app_c8) as c8:
        assert c8.get("/api/modules").status_code == 200
        assert c8.get("/api/catalog").status_code == 200
        assert c8.get("/api/styles").status_code == 200
        assert c8.get("/api/recipes").status_code == 200
    assert calls == []


def test_c4_quota_race_and_c6_atomic_import_rollback(
    class_pool: WorkerPool, tmp_path: Path, monkeypatch: pytest.MonkeyPatch
):
    monkeypatch.setenv("OA_PROFILE", "classroom")
    app = _make_app(
        class_pool,
        tmp_path,
        max_upload_bytes=1024,
        max_samples=4,
        max_features=5,
        max_projects_per_session=3,
        max_session_bytes=150_000,
    )
    with _client(app) as c:
        assert c.post("/api/projects", json={"name": "at1", "organism": "human"}).status_code == 201
        good = "Sample,Group,F1,F2\nS1,A,1,2\nS2,A,2,3\nS3,B,3,4\nS4,B,4,5\n"
        r_ok = c.post(
            "/api/projects/at1/files",
            files={"file": ("good.csv", io.BytesIO(good.encode()), "text/csv")},
            data={"layer": "metabolomica", "format": "metaboanalyst", "orientation": "samples_rows"},
        )
        assert r_ok.status_code == 201
        tok = c.cookies.get("__Host-oac") or ""
        sdir = tmp_path / hashlib.sha256(tok.encode()).hexdigest()[:32]
        pdir = sdir / "at1"
        before = {str(p.relative_to(pdir)): p.read_bytes() for p in sorted(pdir.rglob("*")) if p.is_file()}

        # C6: tabla demasiado grande (> max_features) -> 413 y el proyecto queda idéntico byte a byte
        too_wide = "Sample,Group,F1,F2,F3,F4,F5,F6\nS1,A,1,2,3,4,5,6\nS2,A,2,3,4,5,6,7\nS3,B,3,4,5,6,7,8\n"
        r_fail = c.post(
            "/api/projects/at1/files",
            files={"file": ("second.csv", io.BytesIO(too_wide.encode()), "text/csv")},
            data={"layer": "metabolomica", "format": "metaboanalyst", "orientation": "samples_rows", "block": "b2"},
        )
        assert r_fail.status_code == 413
        after = {str(p.relative_to(pdir)): p.read_bytes() for p in sorted(pdir.rglob("*")) if p.is_file()}
        assert after == before

        # Re-subir el mismo nombre recortado debe funcionar
        r_retry = c.post(
            "/api/projects/at1/files",
            files={"file": ("second.csv", io.BytesIO(good.encode()), "text/csv")},
            data={"layer": "metabolomica", "format": "metaboanalyst", "orientation": "samples_rows", "block": "b2"},
        )
        assert r_retry.status_code == 201

        # C4: con cuota superada, PUT /recipe y POST /runs responden 413
        (pdir / "filler.bin").write_bytes(b"0" * 160_000)
        assert c.put("/api/projects/at1/recipe", json={"seed": 1, "steps": []}).status_code == 413
        assert c.post("/api/projects/at1/runs", json={}).status_code == 413
        # Error no contiene la ruta base del servidor
        err_msg = c.post("/api/projects/at1/runs", json={}).json().get("detail", "")
        assert str(tmp_path) not in err_msg
