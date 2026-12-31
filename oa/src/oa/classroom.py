"""Modo servidor de Omics Atelier Classroom (T100; M16-4 a M16-9, M16-11).

Lista blanca estricta de rutas, sesiones anónimas por cookie `__Host-oac`, cuotas y limpieza en proceso.
Sin `subprocess`, sin CORS y sin rutas de equipo ni de CraftBio.
"""

from __future__ import annotations

import asyncio
import contextlib
import csv
import hashlib
import io
import json
import os
import re
import secrets
import shutil
import tempfile
import threading
import time
import urllib.parse
import uuid
from collections.abc import AsyncIterator
from dataclasses import dataclass, field
from pathlib import Path
from typing import Any

import pyarrow.parquet as pq
import yaml
from fastapi import FastAPI, File, Form, HTTPException, Request, UploadFile
from fastapi.responses import FileResponse, JSONResponse, StreamingResponse
from fastapi.staticfiles import StaticFiles
from pydantic import BaseModel, Field, ValidationError
from starlette.middleware.trustedhost import TrustedHostMiddleware
from starlette.routing import Match
from starlette.types import ASGIApp, Message, Receive, Scope, Send

from oa import __version__
from oa.api import (
    FIGURE_RE,
    NAME_RE,
    RESULT_RE,
    RUN_RE,
    STEP_RE,
    UPLOAD_NAME_RE,
    DemoRequest,
    Job,
    NewProject,
    PasteTableRequest,
    PptxRequest,
    RenderRequest,
    RolesChange,
    RunRequest,
    StepRequest,
    _clean_event,
    _json_value,
    _safe_cell,
    _save_upload,
    build_comparison,
    build_run_zip,
    build_summary,
    read_recipe_file,
    rechain_steps,
    web_dist,
    write_recipe_file,
)
from oa.engine import EngineError
from oa.workers import PROTOCOL_VERSION, WorkerPool

SESSION_COOKIE = "__Host-oac"
_COOKIE_RE = re.compile(r"^[A-Za-z0-9_-]{32,128}$")
_SID_RE = re.compile(r"^[0-9a-f]{32}$")
_ALLOWED_RUN_FILES = {"recipe.yaml", "commands.R", "manifest.json", "log.jsonl", "presentation.pptx"}
_ALLOWED_RUN_FILE_SUBDIRS = {"presentation.pptx": "report"}
_MUTATING_METHODS = {"POST", "PUT", "DELETE", "PATCH"}
_ALLOWED_RENDER_WIDTHS = {55.0, 75.0, 85.0, 89.0, 120.0, 183.0, 250.0}
_ALLOWED_RENDER_DPIS = {72, 150, 300, 600}
_DEFAULT_MAX_JSON_BYTES = 1024 * 1024
_UPLOAD_OVERHEAD_BYTES = 1024 * 1024

CLASSROOM_ALLOWED_ROUTES: frozenset[tuple[str, str]] = frozenset(
    {
        ("GET", "/api/health"),
        ("GET", "/api/profile"),
        ("GET", "/api/modules"),
        ("GET", "/api/catalog"),
        ("GET", "/api/styles"),
        ("GET", "/api/modules/{module_id}"),
        ("GET", "/api/recipes"),
        ("GET", "/api/recipes/{recipe_id}"),
        ("GET", "/api/projects"),
        ("POST", "/api/projects"),
        ("GET", "/api/projects/{name}"),
        ("POST", "/api/projects/{name}/files"),
        ("POST", "/api/projects/{name}/paste"),
        ("POST", "/api/projects/{name}/demo"),
        ("GET", "/api/projects/{name}/hydration"),
        ("POST", "/api/projects/{name}/roles/confirm"),
        ("GET", "/api/projects/{name}/summary"),
        ("GET", "/api/projects/{name}/samples"),
        ("GET", "/api/projects/{name}/features"),
        ("GET", "/api/projects/{name}/validate"),
        ("GET", "/api/projects/{name}/recipe"),
        ("PUT", "/api/projects/{name}/recipe"),
        ("PUT", "/api/projects/{name}/steps/{step_id}"),
        ("DELETE", "/api/projects/{name}/steps/{step_id}"),
        ("POST", "/api/projects/{name}/runs"),
        ("GET", "/api/jobs/{job_id}/events"),
        ("GET", "/api/projects/{name}/runs"),
        ("GET", "/api/projects/{name}/compare"),
        ("GET", "/api/projects/{name}/runs/{run}/manifest"),
        ("GET", "/api/projects/{name}/runs/{run}/results/{file}"),
        ("GET", "/api/projects/{name}/runs/{run}/results/{file}/csv"),
        ("GET", "/api/projects/{name}/runs/{run}/feature/{feature_id}"),
        ("POST", "/api/projects/{name}/runs/{run}/render"),
        ("POST", "/api/projects/{name}/runs/{run}/pptx"),
        ("GET", "/api/projects/{name}/runs/{run}/files/{file}"),
        ("GET", "/api/projects/{name}/runs/{run}/zip"),
        ("GET", "/api/projects/{name}/runs/{run}/figures/{file}"),
    }
)


class _RecipeStepPayload(BaseModel):
    id: str = Field(pattern=r"^[A-Za-z][A-Za-z0-9_]{0,63}$")
    module: str = Field(pattern=r"^[a-z][a-z0-9_]*$")
    params: dict[str, Any] = Field(default_factory=dict)
    input: str | None = None
    parent: str | None = None


class _RecipePayload(BaseModel):
    seed: int = 20261126
    style: dict[str, Any] | None = None
    steps: list[_RecipeStepPayload] = Field(default_factory=list)


@dataclass
class ClassroomConfig:
    base_dir: Path
    allowed_hosts: list[str] = field(default_factory=lambda: ["127.0.0.1", "localhost"])
    proxies: list[str] = field(default_factory=list)
    max_upload_bytes: int = 20 * 1024 * 1024
    allowed_extensions: set[str] = field(default_factory=lambda: {".csv", ".tsv", ".txt", ".xlsx"})
    max_samples: int = 2000
    max_features: int = 20_000
    max_projects_per_session: int = 3
    max_session_bytes: int = 200 * 1024 * 1024
    max_active_jobs_per_session: int = 1
    max_streams_per_session: int = 2
    max_queue_size: int = 100
    job_timeout_s: float = 180.0
    workers: int = 4
    worker_memory_gb: float = 2.0
    session_ttl_hours: float = 12.0
    cleanup_interval_s: float = 900.0


def _env_int(name: str, default: int) -> int:
    raw = os.environ.get(name, "").strip()
    return int(raw) if raw else default


def _env_float(name: str, default: float) -> float:
    raw = os.environ.get(name, "").strip()
    return float(raw) if raw else default


def classroom_config_from_env(base_dir: Path, profile: dict[str, Any] | None = None) -> ClassroomConfig:
    lims = (profile or {}).get("limits") or {}
    raw_hosts = os.environ.get("OA_CLASSROOM_HOSTS", "127.0.0.1,localhost")
    hosts = [h.strip() for h in raw_hosts.split(",") if h.strip()] or ["127.0.0.1", "localhost"]
    raw_proxies = os.environ.get("OA_CLASSROOM_PROXIES", "")
    proxies = [p.strip() for p in raw_proxies.split(",") if p.strip()]
    raw_exts = os.environ.get("OA_CLASSROOM_ALLOWED_EXTENSIONS", "").strip()
    if raw_exts:
        exts = {e.strip().lower() for e in raw_exts.split(",") if e.strip()}
    else:
        exts = {str(e).lower() for e in (lims.get("allowed_extensions") or [".csv", ".tsv", ".txt", ".xlsx"])}
    workers = _env_int("OA_CLASSROOM_WORKERS", int(lims.get("worker_pool_size", 4)))
    if workers < 1:
        raise ValueError("OA_CLASSROOM_WORKERS debe ser >= 1.")
    return ClassroomConfig(
        base_dir=Path(base_dir).resolve(),
        allowed_hosts=hosts,
        proxies=proxies,
        max_upload_bytes=_env_int("OA_CLASSROOM_MAX_UPLOAD_BYTES", int(lims.get("max_upload_bytes", 20 * 1024 * 1024))),
        allowed_extensions=exts,
        max_samples=_env_int("OA_CLASSROOM_MAX_SAMPLES", int(lims.get("max_samples", 2000))),
        max_features=_env_int("OA_CLASSROOM_MAX_FEATURES", int(lims.get("max_features", 20_000))),
        max_projects_per_session=_env_int("OA_CLASSROOM_MAX_PROJECTS", int(lims.get("max_projects_per_session", 3))),
        max_session_bytes=_env_int(
            "OA_CLASSROOM_MAX_SESSION_BYTES", int(lims.get("max_session_bytes", 200 * 1024 * 1024))
        ),
        max_active_jobs_per_session=_env_int(
            "OA_CLASSROOM_MAX_ACTIVE_JOBS", int(lims.get("max_active_jobs_per_session", 1))
        ),
        max_streams_per_session=_env_int("OA_CLASSROOM_MAX_STREAMS", 2),
        max_queue_size=_env_int("OA_CLASSROOM_MAX_QUEUE", int(lims.get("max_queue_size", 100))),
        job_timeout_s=_env_float("OA_CLASSROOM_JOB_TIMEOUT_S", float(lims.get("job_timeout_s", 180.0))),
        workers=workers,
        worker_memory_gb=_env_float("OA_CLASSROOM_WORKER_MEMORY_GB", float(lims.get("worker_memory_gb", 2.0))),
        session_ttl_hours=_env_float("OA_CLASSROOM_SESSION_TTL_HOURS", float(lims.get("session_ttl_hours", 12.0))),
        cleanup_interval_s=_env_float("OA_CLASSROOM_CLEANUP_INTERVAL_S", 900.0),
    )


def _session_id(token: str) -> str:
    return hashlib.sha256(token.encode("utf-8")).hexdigest()[:32]


def _host_matches(host: str, pattern: str) -> bool:
    h = host.lower()
    p = pattern.lower()
    if p == "*":
        return True
    if p.startswith("*."):
        return h.endswith(p[1:])
    return h == p


def _norm_netloc(scheme: str, host: str, port: int | None) -> str:
    default = 443 if scheme == "https" else 80
    return f"{host.lower()}:{port or default}"


def _origin_ok(origin: str, host_header: str, allowed_hosts: list[str]) -> bool:
    if not origin:
        return False
    parsed = urllib.parse.urlparse(origin)
    if parsed.scheme not in {"http", "https"} or not parsed.hostname:
        return False
    if not any(_host_matches(parsed.hostname, pat) for pat in allowed_hosts):
        return False
    try:
        o_port = parsed.port
    except ValueError:
        return False
    hp = urllib.parse.urlparse(f"{parsed.scheme}://{host_header}")
    if not hp.hostname:
        return False
    try:
        h_port = hp.port
    except ValueError:
        return False
    return _norm_netloc(parsed.scheme, parsed.hostname, o_port) == _norm_netloc(parsed.scheme, hp.hostname, h_port)


def _dir_size_bytes(path: Path) -> int:
    if not path.is_dir():
        return 0
    total = 0
    for f in path.rglob("*"):
        if f.is_file() and not f.is_symlink():
            try:
                total += f.stat().st_size
            except OSError:
                continue
    return total


def _last_seen(session_dir: Path) -> float:
    marker = session_dir / ".last_seen"
    try:
        m_dir = session_dir.stat().st_mtime
        m_mark = marker.stat().st_mtime if marker.is_file() else 0.0
        return max(m_dir, m_mark)
    except OSError:
        return 0.0


def _touch_session(session_dir: Path) -> None:
    if not session_dir.is_dir():
        return
    with contextlib.suppress(OSError):
        (session_dir / ".last_seen").touch()


def cleanup_expired_sessions(
    base_dir: Path,
    ttl_s: float,
    now: float | None = None,
    active_sids: set[str] | None = None,
) -> int:
    if not base_dir.is_dir():
        return 0
    ts = time.time() if now is None else now
    protected = active_sids or set()
    removed = 0
    for child in list(base_dir.iterdir()):
        if not _SID_RE.fullmatch(child.name) or child.is_symlink() or not child.is_dir():
            continue
        if child.name in protected:
            continue
        if ts - _last_seen(child) > ttl_s:
            shutil.rmtree(child, ignore_errors=True)
            removed += 1
    return removed


def _sanitize_error(msg: str, base: Path) -> str:
    return msg.replace(str(base), "<base>")


def _body_limit_for_path(path: str, max_upload_bytes: int) -> int:
    if re.fullmatch(r"/api/projects/[^/]+/(files|paste)", path):
        return max_upload_bytes + _UPLOAD_OVERHEAD_BYTES
    return _DEFAULT_MAX_JSON_BYTES


class _BodyLimitExceeded(Exception):
    pass


class _ClassroomBodyLimitMiddleware:
    """ASGI externo: corta bytes en vuelo, valida Host/Origin antes de leer y bloquea NUL (`%00`)."""

    def __init__(self, app: ASGIApp, config: ClassroomConfig) -> None:
        self.app = app
        self.config = config

    async def __call__(self, scope: Scope, receive: Receive, send: Send) -> None:
        if scope["type"] != "http":
            await self.app(scope, receive, send)
            return
        path = scope.get("path", "")
        if "\x00" in path or "%00" in scope.get("raw_path", b"").decode("latin-1", "ignore").lower():
            resp = JSONResponse(status_code=400, content={"detail": "Ruta no válida."})
            await resp(scope, receive, send)
            return
        headers = {k.decode("latin-1").lower(): v.decode("latin-1") for k, v in scope.get("headers", [])}
        host_hdr = headers.get("host", "")
        hp = urllib.parse.urlparse(f"http://{host_hdr}")
        if not hp.hostname or not any(_host_matches(hp.hostname, pat) for pat in self.config.allowed_hosts):
            resp = JSONResponse(status_code=400, content={"detail": "Host no permitido."})
            await resp(scope, receive, send)
            return
        method = scope.get("method", "GET")
        if path.startswith("/api/") and method in _MUTATING_METHODS:
            if not _origin_ok(headers.get("origin", ""), host_hdr, self.config.allowed_hosts):
                resp = JSONResponse(status_code=403, content={"detail": "Origen no permitido."})
                await resp(scope, receive, send)
                return
            limit = _body_limit_for_path(path, self.config.max_upload_bytes)
            cl_raw = headers.get("content-length")
            if cl_raw is not None:
                try:
                    if int(cl_raw) > limit:
                        resp = JSONResponse(status_code=413, content={"detail": "El cuerpo supera el tamaño máximo."})
                        await resp(scope, receive, send)
                        return
                except ValueError:
                    resp = JSONResponse(status_code=400, content={"detail": "Content-Length no válido."})
                    await resp(scope, receive, send)
                    return

            received = 0

            async def limited_receive() -> Message:
                nonlocal received
                msg = await receive()
                if msg["type"] == "http.request":
                    received += len(msg.get("body", b""))
                    if received > limit:
                        raise _BodyLimitExceeded()
                return msg

            try:
                await self.app(scope, limited_receive, send)
            except _BodyLimitExceeded:
                resp = JSONResponse(status_code=413, content={"detail": "El cuerpo supera el tamaño máximo."})
                await resp(scope, receive, send)
            return

        await self.app(scope, receive, send)


def create_classroom_app(config: ClassroomConfig, pool: WorkerPool) -> FastAPI:
    if config.workers < 1:
        raise ValueError("OA_CLASSROOM_WORKERS debe ser >= 1.")
    profile_name = os.environ.get("OA_PROFILE", "").strip().lower()
    if profile_name != "classroom":
        raise ValueError("oa classroom serve requiere OA_PROFILE=classroom.")
    prof_raw = pool.call("oa_profile_info", {})
    if not isinstance(prof_raw, dict) or not prof_raw.get("active") or prof_raw.get("id") != "classroom":
        raise ValueError("El perfil activo en el motor R no es 'classroom'.")

    prof = dict(prof_raw)
    prof["limits"] = {
        **(prof_raw.get("limits") or {}),
        "max_upload_bytes": config.max_upload_bytes,
        "allowed_extensions": sorted(config.allowed_extensions),
        "max_samples": config.max_samples,
        "max_features": config.max_features,
        "max_projects_per_session": config.max_projects_per_session,
        "max_session_bytes": config.max_session_bytes,
        "max_active_jobs_per_session": config.max_active_jobs_per_session,
        "max_streams_per_session": config.max_streams_per_session,
        "max_queue_size": config.max_queue_size,
        "job_timeout_s": config.job_timeout_s,
        "worker_pool_size": config.workers,
        "worker_memory_gb": config.worker_memory_gb,
        "session_ttl_hours": config.session_ttl_hours,
    }

    base = Path(config.base_dir).resolve()
    base.mkdir(parents=True, exist_ok=True)
    allowed_layers = set(prof.get("layers") or [])
    allowed_formats = set(prof.get("formats") or [])
    allowed_modules = set(prof.get("modules") or [])
    allowed_exts = {e.lower() for e in config.allowed_extensions}

    # C8: respuestas fijas precalculadas en memoria al arrancar
    cached_modules = pool.call(
        "oa_modules",
        {"include_hidden": False, "domain": "", "include_experimental": False, "include_deprecated": False},
    )
    cached_catalog = pool.call(
        "oa_catalog",
        {"domain": "", "include_experimental": False, "include_deprecated": False},
    )
    if not isinstance(cached_catalog, list):
        cached_catalog = []
    cached_styles = pool.call("oa_styles", {})
    cached_recipes = pool.call("oa_recipe_templates", {})
    cached_mod_info: dict[str, Any] = {}
    cached_rec_info: dict[str, Any] = {}

    cleanup_expired_sessions(base, config.session_ttl_hours * 3600.0)

    jobs: dict[str, tuple[str, Job]] = {}
    job_lock = threading.Lock()
    active_by_session: dict[str, int] = {}
    streams_by_session: dict[str, int] = {}
    session_locks: dict[str, threading.Lock] = {}
    in_flight = 0
    stop_cleanup = threading.Event()

    def _get_session_lock(sid: str) -> threading.Lock:
        with job_lock:
            lk = session_locks.get(sid)
            if lk is None:
                lk = threading.Lock()
                session_locks[sid] = lk
            return lk

    def _reserve_job_slot(sid: str) -> None:
        nonlocal in_flight
        with job_lock:
            if active_by_session.get(sid, 0) >= config.max_active_jobs_per_session:
                raise HTTPException(status_code=429, detail="Ya tienes un trabajo en marcha en esta sesión.")
            if in_flight >= config.max_queue_size:
                raise HTTPException(status_code=429, detail="Cola de trabajos llena; inténtalo en unos segundos.")
            active_by_session[sid] = active_by_session.get(sid, 0) + 1
            in_flight += 1

    def _release_job_slot(sid: str) -> None:
        nonlocal in_flight
        with job_lock:
            in_flight = max(0, in_flight - 1)
            rem = active_by_session.get(sid, 1) - 1
            if rem <= 0:
                active_by_session.pop(sid, None)
            else:
                active_by_session[sid] = rem

    def _cleanup_loop() -> None:
        while not stop_cleanup.wait(max(0.1, config.cleanup_interval_s)):
            with job_lock:
                active = {sid for sid, cnt in active_by_session.items() if cnt > 0}
                dead_ids = [jid for jid, (sid, jb) in jobs.items() if jb.done and sid not in active]
            cleanup_expired_sessions(base, config.session_ttl_hours * 3600.0, active_sids=active)
            with job_lock:
                for jid in dead_ids:
                    sid, _ = jobs.get(jid, ("", None))  # type: ignore[assignment]
                    if sid and not (base / sid).is_dir():
                        jobs.pop(jid, None)

    threading.Thread(target=_cleanup_loop, daemon=True, name="oac-cleanup").start()

    app = FastAPI(title=prof["title"], version=__version__, docs_url=None, redoc_url=None, openapi_url=None)
    app.state.profile = prof
    app.state.config = config
    app.state.stop_cleanup = stop_cleanup

    @app.middleware("http")
    async def classroom_security_middleware(request: Request, call_next: Any) -> Any:
        path = request.url.path
        if path == "/api/health":
            return await call_next(request)
        if path.startswith("/api/"):
            matched = False
            for r in app.router.routes:
                rpath = getattr(r, "path", "")
                if rpath in {"/assets", "/{path:path}"}:
                    continue
                m, _ = r.matches(request.scope)
                if m == Match.FULL and (request.method, rpath) in CLASSROOM_ALLOWED_ROUTES:
                    matched = True
                    break
            if not matched:
                return JSONResponse(status_code=404, content={"detail": "No existe."})
        if path.startswith("/api/") and request.method in _MUTATING_METHODS:
            origin = request.headers.get("origin", "")
            host_hdr = request.headers.get("host", "")
            if not _origin_ok(origin, host_hdr, config.allowed_hosts):
                return JSONResponse(status_code=403, content={"detail": "Origen no permitido."})
        cookie = request.cookies.get(SESSION_COOKIE, "")
        mint_token: str | None = None
        if not _COOKIE_RE.fullmatch(cookie):
            mint_token = secrets.token_urlsafe(32)
            cookie = mint_token
        sid = _session_id(cookie)
        request.state.sid = sid
        _touch_session(base / sid)
        resp = await call_next(request)
        if mint_token is not None:
            resp.set_cookie(
                SESSION_COOKIE,
                mint_token,
                httponly=True,
                secure=True,
                samesite="lax",
                path="/",
            )
        return resp

    app.add_middleware(TrustedHostMiddleware, allowed_hosts=config.allowed_hosts)
    app.add_middleware(_ClassroomBodyLimitMiddleware, config=config)

    def call(fn: str, args: dict[str, Any], timeout: float | None = None) -> Any:
        try:
            t_lim = config.job_timeout_s if timeout is None else timeout
            return pool.call(fn, args, timeout=t_lim, total_timeout=t_lim)
        except EngineError as exc:
            raise HTTPException(status_code=400, detail=_sanitize_error(str(exc), base)) from exc

    def session_root(request: Request) -> Path:
        return (base / request.state.sid).resolve()

    def project_dir(request: Request, name: str) -> Path:
        if not re.fullmatch(NAME_RE, name):
            raise HTTPException(status_code=400, detail="Nombre de proyecto no válido.")
        sroot = session_root(request)
        d = (sroot / name).resolve()
        if not d.is_relative_to(sroot) or not (d / "project.yaml").is_file():
            raise HTTPException(status_code=404, detail=f"No existe el proyecto {name}.")
        return d

    def run_dir(request: Request, name: str, run: str) -> Path:
        if not RUN_RE.fullmatch(run):
            raise HTTPException(status_code=400, detail="Identificador de run no válido.")
        d = (project_dir(request, name) / "runs" / run).resolve()
        if not d.is_dir():
            raise HTTPException(status_code=404, detail="No existe el run.")
        return d

    def check_session_quota(sroot: Path, extra_bytes: int = 0) -> None:
        if _dir_size_bytes(sroot) + extra_bytes > config.max_session_bytes:
            raise HTTPException(status_code=413, detail="La sesión supera el límite de espacio permitido.")

    def _validate_recipe_payload(raw_recipe: dict[str, Any]) -> dict[str, Any]:
        try:
            parsed = _RecipePayload.model_validate(raw_recipe)
        except ValidationError as exc:
            raise HTTPException(status_code=400, detail="Receta mal formada.") from exc
        for st in parsed.steps:
            if st.module not in allowed_modules:
                raise HTTPException(status_code=400, detail=f"Módulo fuera del perfil classroom: {st.module}")
        return parsed.model_dump(exclude_none=True)

    def import_with_dim_check(sroot: Path, d: Path, import_args: dict[str, Any]) -> Any:
        # C6: importar en una copia temporal del proyecto y sustituir solo si todo va bien
        stage = Path(tempfile.mkdtemp(prefix=".stage-", dir=sroot))
        try:
            stage_proj = stage / d.name
            shutil.copytree(d, stage_proj, ignore=shutil.ignore_patterns(".upload-*", ".paste-*", ".demo-*"))
            args_copy = {**import_args, "project": str(stage_proj)}
            res = call("oa_import", args_copy)
            n_samples = int(res.get("n_samples", 0)) if isinstance(res, dict) else 0
            n_features = int(res.get("n_features", 0)) if isinstance(res, dict) else 0
            if n_samples > config.max_samples or n_features > config.max_features:
                raise HTTPException(
                    status_code=413,
                    detail=f"Tabla fuera de límite: {n_samples} muestras × {n_features} features "
                    f"(máximo {config.max_samples} × {config.max_features}).",
                )
            extra = max(0, _dir_size_bytes(stage_proj) - _dir_size_bytes(d))
            check_session_quota(sroot, extra)
            # Sustituir solo los artefactos mutados por la importación
            for sub_name in ("inputs", "data"):
                src = stage_proj / sub_name
                dst = d / sub_name
                if src.is_dir():
                    bak = stage / f"_bak_{sub_name}"
                    if dst.is_dir():
                        shutil.move(str(dst), str(bak))
                    try:
                        shutil.move(str(src), str(dst))
                    except Exception:
                        if bak.is_dir() and not dst.exists():
                            shutil.move(str(bak), str(dst))
                        raise
            pyaml_src = stage_proj / "project.yaml"
            if pyaml_src.is_file():
                tmp_yaml = d / ".project.yaml.tmp"
                shutil.copy2(pyaml_src, tmp_yaml)
                tmp_yaml.replace(d / "project.yaml")
            return res
        finally:
            shutil.rmtree(stage, ignore_errors=True)

    # ------------------------------------------------------------------ catálogo (C8: en memoria)
    @app.get("/api/health")
    async def health() -> dict[str, Any]:
        return {"ok": True, "version": __version__, "protocol": PROTOCOL_VERSION}

    @app.get("/api/profile")
    async def profile() -> Any:
        return prof

    @app.get("/api/modules")
    async def modules(domain: str = "", include_experimental: bool = False, include_deprecated: bool = False) -> Any:
        return cached_modules

    @app.get("/api/catalog")
    async def catalog(domain: str = "", include_experimental: bool = False, include_deprecated: bool = False) -> Any:
        return cached_catalog

    @app.get("/api/styles")
    async def styles() -> Any:
        return cached_styles

    @app.get("/api/modules/{module_id}")
    def module_info(module_id: str) -> Any:
        if not re.fullmatch(r"[a-z][a-z0-9_]*", module_id):
            raise HTTPException(status_code=400, detail="Identificador de módulo no válido.")
        if module_id not in cached_mod_info:
            cached_mod_info[module_id] = call("oa_module_info", {"id": module_id})
        return cached_mod_info[module_id]

    @app.get("/api/recipes")
    async def recipe_templates() -> Any:
        return cached_recipes

    @app.get("/api/recipes/{recipe_id}")
    def recipe_template(recipe_id: str) -> Any:
        if not re.fullmatch(r"[a-z][a-z0-9_]*", recipe_id):
            raise HTTPException(status_code=400, detail="Identificador de receta no válido.")
        if recipe_id not in cached_rec_info:
            cached_rec_info[recipe_id] = call("oa_recipe_template", {"id": recipe_id})
        return cached_rec_info[recipe_id]

    # ------------------------------------------------------------------ proyectos (aislados por sesión)
    @app.get("/api/projects")
    def list_projects(request: Request) -> list[str]:
        sroot = session_root(request)
        if not sroot.is_dir():
            return []
        return sorted(p.parent.name for p in sroot.glob("*/project.yaml"))

    @app.post("/api/projects", status_code=201)
    def new_project(request: Request, body: NewProject) -> dict[str, Any]:
        if body.domain != "oa":
            raise HTTPException(status_code=400, detail=f"Dominio fuera del perfil classroom: {body.domain}")
        if body.sensitivity == "clinical" or body.data_tier == "clinical_anon_l2":
            raise HTTPException(status_code=400, detail="Datos clínicos no permitidos en el perfil classroom.")
        sroot = session_root(request)
        with _get_session_lock(request.state.sid):
            sroot.mkdir(parents=True, exist_ok=True)
            existing = sorted(p.parent.name for p in sroot.glob("*/project.yaml"))
            if body.name not in existing and len(existing) >= config.max_projects_per_session:
                raise HTTPException(
                    status_code=429,
                    detail=f"Máximo de {config.max_projects_per_session} proyectos por sesión.",
                )
            check_session_quota(sroot)
            args: dict[str, Any] = {
                "path": str(sroot / body.name),
                "organism": body.organism,
                "domain": "oa",
                "sensitivity": "internal",
            }
            if body.data_tier:
                args["data_tier"] = body.data_tier
            call("oa_project_init", args)
        return {"name": body.name, "domain": "oa"}

    @app.get("/api/projects/{name}")
    def get_project(request: Request, name: str) -> Any:
        return call("oa_read_project", {"path": str(project_dir(request, name))})

    @app.post("/api/projects/{name}/files", status_code=201)
    def upload(
        request: Request,
        name: str,
        file: UploadFile = File(...),  # noqa: B008
        layer: str = Form(...),
        format: str = Form("table"),
        block: str | None = Form(None),
        orientation: str = Form("auto"),
    ) -> Any:
        d = project_dir(request, name)
        fname = file.filename or ""
        if not UPLOAD_NAME_RE.fullmatch(fname) or "/" in fname or "\\" in fname:
            raise HTTPException(status_code=400, detail="Nombre de fichero no válido.")
        if Path(fname).suffix.lower() not in allowed_exts:
            raise HTTPException(status_code=415, detail=f"Extensión no admitida: {Path(fname).suffix}")
        if layer not in allowed_layers:
            raise HTTPException(status_code=400, detail=f"Capa fuera del perfil classroom: {layer}")
        if format not in allowed_formats:
            raise HTTPException(status_code=400, detail=f"Formato fuera del perfil classroom: {format}")
        sroot = session_root(request)
        with _get_session_lock(request.state.sid):
            check_session_quota(sroot)
            tmp_dir = Path(tempfile.mkdtemp(prefix=".upload-", dir=sroot))
            try:
                dest = tmp_dir / fname
                _save_upload(file, dest, config.max_upload_bytes)
                check_session_quota(sroot)
                args: dict[str, Any] = {
                    "project": str(d),
                    "file": str(dest),
                    "layer": layer,
                    "format": format,
                    "orientation": orientation,
                }
                if block:
                    args["block"] = block
                return import_with_dim_check(sroot, d, args)
            finally:
                shutil.rmtree(tmp_dir, ignore_errors=True)

    @app.post("/api/projects/{name}/paste", status_code=201)
    def paste_table(request: Request, name: str, body: PasteTableRequest) -> Any:
        d = project_dir(request, name)
        if body.raw_only:
            raise HTTPException(status_code=400, detail="raw_only no está permitido en el perfil classroom.")
        if body.layer not in allowed_layers:
            raise HTTPException(status_code=400, detail=f"Capa fuera del perfil classroom: {body.layer}")
        if body.format not in allowed_formats:
            raise HTTPException(status_code=400, detail=f"Formato fuera del perfil classroom: {body.format}")
        raw_text = body.text.strip()
        if not raw_text:
            raise HTTPException(status_code=400, detail="El contenido pegado está vacío.")
        raw_bytes = raw_text.encode("utf-8")
        if len(raw_bytes) > config.max_upload_bytes:
            raise HTTPException(status_code=413, detail="El contenido supera el tamaño máximo.")
        sroot = session_root(request)
        first_line = raw_text.splitlines()[0]
        default_ext = ".tsv" if "\t" in first_line else ".csv"
        fname = body.filename.strip() or f"pasted_table{default_ext}"
        if not UPLOAD_NAME_RE.fullmatch(fname) or "/" in fname or "\\" in fname:
            fname = f"pasted_table{default_ext}"
        if Path(fname).suffix.lower() not in {".csv", ".tsv", ".txt"}:
            fname = f"{Path(fname).stem}{default_ext}"
        with _get_session_lock(request.state.sid):
            check_session_quota(sroot, len(raw_bytes))
            tmp_dir = Path(tempfile.mkdtemp(prefix=".paste-", dir=sroot))
            try:
                dest = tmp_dir / fname
                dest.write_text(raw_text + "\n", encoding="utf-8")
                args: dict[str, Any] = {
                    "project": str(d),
                    "file": str(dest),
                    "layer": body.layer,
                    "format": body.format,
                    "orientation": body.orientation,
                }
                if body.block:
                    args["block"] = body.block
                return import_with_dim_check(sroot, d, args)
            finally:
                shutil.rmtree(tmp_dir, ignore_errors=True)

    @app.post("/api/projects/{name}/demo", status_code=201)
    def load_demo(request: Request, name: str, body: DemoRequest) -> dict[str, Any]:
        if body.demo_id != "metabolomics_qc":
            raise HTTPException(status_code=400, detail=f"Ejemplo fuera del perfil classroom: {body.demo_id}")
        d = project_dir(request, name)
        sroot = session_root(request)
        with _get_session_lock(request.state.sid):
            check_session_quota(sroot)
            tmp_dir = Path(tempfile.mkdtemp(prefix=".demo-", dir=sroot))
            try:
                call("oa_write_synthetic_fixtures", {"dir": str(tmp_dir)})
                import_with_dim_check(
                    sroot,
                    d,
                    {
                        "project": str(d),
                        "file": str(tmp_dir / "metaboanalyst_rows.csv"),
                        "layer": "metabolomica",
                        "format": "metaboanalyst",
                        "orientation": "auto",
                    },
                )
                call("oa_confirm_roles", {"project": str(d), "confirm_all": True})
                return {"demo_id": body.demo_id, "summary": build_summary(d)}
            finally:
                shutil.rmtree(tmp_dir, ignore_errors=True)

    @app.get("/api/projects/{name}/hydration")
    def hydration(request: Request, name: str) -> dict[str, Any]:
        d = project_dir(request, name)
        rec_file = d / "recipe.yaml"
        rec = yaml.safe_load(rec_file.read_text(encoding="utf-8")) if rec_file.is_file() else {"steps": []}
        runs = list_runs(request, name)
        latest_run = runs[0]["run_id"] if runs else None
        man = None
        if latest_run:
            man_path = d / "runs" / latest_run / "manifest.json"
            if man_path.is_file():
                man = json.loads(man_path.read_text(encoding="utf-8"))
        steps = (rec or {}).get("steps") or []
        return {
            "name": name,
            "summary": build_summary(d),
            "recipe": rec,
            "latest_run": latest_run,
            "runs_count": len(runs),
            "done_steps": [str(s["id"]) for s in steps if isinstance(s, dict) and s.get("id")],
            "step_modules": {
                str(s["id"]): str(s.get("module", "")) for s in steps if isinstance(s, dict) and s.get("id")
            },
            "manifest": man,
        }

    @app.post("/api/projects/{name}/roles/confirm")
    def confirm_roles(request: Request, name: str, body: RolesChange) -> Any:
        d = project_dir(request, name)
        for col, role in (body.columns or {}).items():
            if isinstance(role, str) and role.startswith("assay:"):
                layer_name = role.split(":", 1)[1]
                if layer_name not in allowed_layers:
                    raise HTTPException(
                        status_code=400, detail=f"Capa fuera del perfil classroom en columna {col}: {layer_name}"
                    )
        with _get_session_lock(request.state.sid):
            check_session_quota(session_root(request))
            if body.columns or body.prior_state:
                with tempfile.NamedTemporaryFile("w", suffix=".yaml", dir=d, delete=False, encoding="utf-8") as fh:
                    yaml.safe_dump({"columns": body.columns or {}, "prior_state": body.prior_state or {}}, fh)
                    roles_file = fh.name
                try:
                    return call("oa_confirm_roles", {"project": str(d), "roles_file": roles_file})
                finally:
                    Path(roles_file).unlink(missing_ok=True)
            return call("oa_confirm_roles", {"project": str(d), "confirm_all": True})

    @app.get("/api/projects/{name}/summary")
    def summary(request: Request, name: str) -> dict[str, Any]:
        return build_summary(project_dir(request, name))

    @app.get("/api/projects/{name}/samples")
    def samples(request: Request, name: str) -> list[dict[str, str]]:
        d = project_dir(request, name)
        ids: list[str] = []
        for b in sorted((d / "data").glob("*/samples.parquet")):
            for sid in pq.read_table(b).column("sample_id").to_pylist():
                if sid not in ids:
                    ids.append(sid)
        groups: dict[str, str] = {}
        design = d / "data" / "design.parquet"
        if design.is_file():
            dt = pq.read_table(design).to_pylist()
            groups = {str(r["sample_id"]): str(r.get("group", "")) for r in dt}
        return [{"sample_id": s, "group": groups.get(s, "")} for s in ids]

    @app.get("/api/projects/{name}/features")
    def features(request: Request, name: str, q: str = "", limit: int = 50) -> list[dict[str, str]]:
        d = project_dir(request, name)
        ql = q.strip().lower()
        out: list[dict[str, str]] = []
        data_dir = d / "data"
        if not data_dir.is_dir():
            return out
        for blk in sorted(data_dir.iterdir()):
            af = blk / "assay.parquet"
            if not af.is_file():
                continue
            for fid in pq.read_table(af, columns=["feature_id"]).column("feature_id").to_pylist():
                sfid = str(fid)
                if not ql or ql in sfid.lower():
                    out.append({"block": blk.name, "feature_id": sfid})
                    if len(out) >= limit:
                        return out
        return out

    @app.get("/api/projects/{name}/validate")
    def validate(request: Request, name: str) -> Any:
        return call("oa_validate", {"project": str(project_dir(request, name))})

    @app.get("/api/projects/{name}/recipe")
    def get_recipe(request: Request, name: str) -> Any:
        return yaml.safe_load((project_dir(request, name) / "recipe.yaml").read_text(encoding="utf-8"))

    @app.put("/api/projects/{name}/recipe")
    def put_recipe(request: Request, name: str, recipe: dict[str, Any]) -> dict[str, bool]:
        d = project_dir(request, name)
        sroot = session_root(request)
        validated = _validate_recipe_payload(recipe)
        with _get_session_lock(request.state.sid):
            check_session_quota(sroot)
            write_recipe_file(d, validated)
        return {"ok": True}

    def _launch_run_locked(sroot: Path, d: Path, sid: str, motivo: str | None) -> dict[str, str]:
        check_session_quota(sroot)
        _reserve_job_slot(sid)
        job_id = uuid.uuid4().hex
        job = Job()
        with job_lock:
            jobs[job_id] = (sid, job)
        args: dict[str, Any] = {"project": str(d), "allow_direct_web": True}
        if motivo:
            args["motivo"] = motivo

        def work() -> None:
            try:
                out = pool.call(
                    "oa_run_recipe",
                    args,
                    timeout=config.job_timeout_s,
                    total_timeout=config.job_timeout_s,
                    on_event=lambda ev: job.push(_clean_event(ev)),
                )
                job.push({"event": "finished", "run_id": Path(str(out)).name}, final=True)
            except Exception as exc:
                job.push({"event": "failed", "error": _sanitize_error(str(exc), base)}, final=True)
            finally:
                _release_job_slot(sid)

        threading.Thread(target=work, daemon=True).start()
        return {"job": job_id}

    @app.put("/api/projects/{name}/steps/{step_id}", status_code=202)
    def upsert_step(request: Request, name: str, step_id: str, body: StepRequest) -> dict[str, str]:
        if not STEP_RE.fullmatch(step_id):
            raise HTTPException(status_code=400, detail="Identificador de paso no válido.")
        d = project_dir(request, name)
        sroot = session_root(request)
        sid = request.state.sid
        with _get_session_lock(sid):
            check_session_quota(sroot)
            _reserve_job_slot(sid)
            try:
                rec = read_recipe_file(d)
                steps = [s for s in rec["steps"] if s.get("id") != step_id]
                new: dict[str, Any] = {"id": step_id, "module": body.module, "params": body.params}
                if body.input:
                    new["parent"] = body.input
                steps.append(new)
                rec["steps"] = rechain_steps(steps)
                write_recipe_file(d, rec)
                job_id = uuid.uuid4().hex
                job = Job()
                with job_lock:
                    jobs[job_id] = (sid, job)
            except Exception:
                _release_job_slot(sid)
                raise

        args: dict[str, Any] = {"project": str(d), "allow_direct_web": True}

        def work() -> None:
            try:
                out = pool.call(
                    "oa_run_recipe",
                    args,
                    timeout=config.job_timeout_s,
                    total_timeout=config.job_timeout_s,
                    on_event=lambda ev: job.push(_clean_event(ev)),
                )
                job.push({"event": "finished", "run_id": Path(str(out)).name}, final=True)
            except Exception as exc:
                job.push({"event": "failed", "error": _sanitize_error(str(exc), base)}, final=True)
            finally:
                _release_job_slot(sid)

        threading.Thread(target=work, daemon=True).start()
        return {"job": job_id}

    @app.delete("/api/projects/{name}/steps/{step_id}")
    def delete_step(request: Request, name: str, step_id: str) -> dict[str, bool]:
        d = project_dir(request, name)
        with _get_session_lock(request.state.sid):
            rec = read_recipe_file(d)
            rec["steps"] = rechain_steps([s for s in rec["steps"] if s.get("id") != step_id])
            write_recipe_file(d, rec)
        return {"ok": True}

    # ------------------------------------------------------------------ runs y trabajos
    @app.post("/api/projects/{name}/runs", status_code=202)
    def start_run(request: Request, name: str, body: RunRequest) -> dict[str, str]:
        d = project_dir(request, name)
        sroot = session_root(request)
        sid = request.state.sid
        with _get_session_lock(sid):
            return _launch_run_locked(sroot, d, sid, body.motivo)

    @app.get("/api/jobs/{job_id}/events")
    async def job_events(request: Request, job_id: str) -> StreamingResponse:
        sid = request.state.sid
        with job_lock:
            entry = jobs.get(job_id)
            if entry is None or entry[0] != sid:
                raise HTTPException(status_code=404, detail="No existe el trabajo.")
            cur_streams = streams_by_session.get(sid, 0)
            if cur_streams >= config.max_streams_per_session:
                raise HTTPException(status_code=429, detail="Demasiadas conexiones de eventos en esta sesión.")
            streams_by_session[sid] = cur_streams + 1
        job = entry[1]

        async def stream() -> AsyncIterator[str]:
            sent = 0
            last_beat = time.monotonic()
            try:
                while True:
                    with job.cond:
                        pending = job.events[sent:]
                        finished = job.done
                    if pending:
                        for ev in pending:
                            yield f"data: {json.dumps(ev, ensure_ascii=False)}\n\n"
                        sent += len(pending)
                        last_beat = time.monotonic()
                        if finished:
                            return
                        continue
                    if finished:
                        return
                    if await request.is_disconnected():
                        return
                    if time.monotonic() - last_beat >= 15.0:
                        yield ": latido\n\n"
                        last_beat = time.monotonic()
                    await asyncio.sleep(0.1)
            finally:
                with job_lock:
                    rem = streams_by_session.get(sid, 1) - 1
                    if rem <= 0:
                        streams_by_session.pop(sid, None)
                    else:
                        streams_by_session[sid] = rem

        return StreamingResponse(stream(), media_type="text/event-stream")

    @app.get("/api/projects/{name}/runs")
    def list_runs(request: Request, name: str) -> list[dict[str, Any]]:
        out = []
        runs_root = project_dir(request, name) / "runs"
        if not runs_root.is_dir():
            return out
        runs = [d for d in runs_root.iterdir() if (d / "manifest.json").is_file()]
        for d in sorted(runs, key=lambda d: (d.name[:15], (d / "manifest.json").stat().st_mtime_ns), reverse=True):
            if RUN_RE.fullmatch(d.name):
                m = json.loads((d / "manifest.json").read_text(encoding="utf-8"))
                out.append({"run_id": d.name, "created": m.get("created"), "confirmatory": m.get("confirmatory")})
        return out

    @app.get("/api/projects/{name}/compare")
    def compare_runs(request: Request, name: str, a: str, b: str) -> dict[str, Any]:
        return build_comparison(name, a, b, run_dir(request, name, a), run_dir(request, name, b))

    @app.get("/api/projects/{name}/runs/{run}/manifest")
    def manifest(request: Request, name: str, run: str) -> Any:
        return json.loads((run_dir(request, name, run) / "manifest.json").read_text(encoding="utf-8"))

    @app.get("/api/projects/{name}/runs/{run}/results/{file}")
    def result_rows(request: Request, name: str, run: str, file: str, limit: int = 100_000) -> dict[str, Any]:
        if not RESULT_RE.fullmatch(file):
            raise HTTPException(status_code=400, detail="Nombre de resultado no válido.")
        f = run_dir(request, name, run) / "results" / file
        if not f.is_file():
            raise HTTPException(status_code=404, detail="No existe el resultado.")
        table = pq.read_table(f)
        cols = table.column_names
        data = table.slice(0, min(max(limit, 1), 100_000)).to_pylist()
        rows = [[_json_value(r[c]) for c in cols] for r in data]
        return {"columns": cols, "rows": rows, "n": table.num_rows}

    @app.get("/api/projects/{name}/runs/{run}/results/{file}/csv")
    def result_csv(request: Request, name: str, run: str, file: str) -> StreamingResponse:
        if not RESULT_RE.fullmatch(file):
            raise HTTPException(status_code=400, detail="Nombre de resultado no válido.")
        f = run_dir(request, name, run) / "results" / file
        if not f.is_file():
            raise HTTPException(status_code=404, detail="No existe el resultado.")
        table = pq.read_table(f)
        buf = io.StringIO()
        w = csv.writer(buf)
        w.writerow([_safe_cell(c) for c in table.column_names])
        for row in table.to_pylist():
            w.writerow([_safe_cell(v) for v in row.values()])
        headers = {"Content-Disposition": f'attachment; filename="{file.removesuffix(".parquet")}.csv"'}
        return StreamingResponse(iter([buf.getvalue()]), media_type="text/csv", headers=headers)

    @app.get("/api/projects/{name}/runs/{run}/feature/{feature_id}")
    def feature_view(request: Request, name: str, run: str, feature_id: str) -> Any:
        if not re.fullmatch(r"[A-Za-z0-9_.:;|/+-]{1,200}", feature_id) or ".." in feature_id:
            raise HTTPException(status_code=400, detail="Identificador de feature no válido.")
        d = run_dir(request, name, run)
        return call("oa_feature_view", {"project": str(d.parent.parent), "run_id": run, "feature_id": feature_id})

    @app.post("/api/projects/{name}/runs/{run}/render")
    def render(request: Request, name: str, run: str, body: RenderRequest) -> dict[str, str]:
        if float(body.width_mm) not in _ALLOWED_RENDER_WIDTHS:
            raise HTTPException(status_code=400, detail="Ancho de figura no permitido en el perfil classroom.")
        if int(body.dpi) not in _ALLOWED_RENDER_DPIS:
            raise HTTPException(status_code=400, detail="Resolución DPI no permitida en el perfil classroom.")
        d = run_dir(request, name, run)
        sroot = session_root(request)
        sid = request.state.sid
        with _get_session_lock(sid):
            check_session_quota(sroot)
            _reserve_job_slot(sid)
        try:
            style = {k: v for k, v in {"preset": body.preset, "palette": body.palette}.items() if v}
            args: dict[str, Any] = {
                "project": str(d.parent.parent),
                "run_id": run,
                "step_id": body.step,
                "figure": body.figure,
                "format": body.format,
                "dpi": body.dpi,
                "width_mm": body.width_mm,
            }
            if style:
                args["style"] = style
            rel = str(call("oa_render_figure", args))
            return {"file": Path(rel).name}
        finally:
            _release_job_slot(sid)

    @app.post("/api/projects/{name}/runs/{run}/pptx")
    def pptx(request: Request, name: str, run: str, body: PptxRequest) -> dict[str, str]:
        d = run_dir(request, name, run)
        sroot = session_root(request)
        sid = request.state.sid
        with _get_session_lock(sid):
            check_session_quota(sroot)
            _reserve_job_slot(sid)
        try:
            args: dict[str, Any] = {"project": str(d.parent.parent), "run_id": run}
            if body.figures:
                args["figures"] = [f for f in body.figures if FIGURE_RE.fullmatch(f)]
            rel = str(call("oa_export_pptx", args))
            return {"file": Path(rel).name}
        finally:
            _release_job_slot(sid)

    @app.get("/api/projects/{name}/runs/{run}/files/{file}")
    def run_file(request: Request, name: str, run: str, file: str) -> FileResponse:
        if file not in _ALLOWED_RUN_FILES:
            raise HTTPException(status_code=404, detail="No existe el fichero.")
        sub = _ALLOWED_RUN_FILE_SUBDIRS.get(file, "")
        f = run_dir(request, name, run) / sub / file
        if not f.is_file():
            raise HTTPException(status_code=404, detail="No existe el fichero (genéralo primero).")
        return FileResponse(f, filename=file)

    @app.get("/api/projects/{name}/runs/{run}/zip")
    def run_zip(request: Request, name: str, run: str) -> StreamingResponse:
        return build_run_zip(name, run, run_dir(request, name, run))

    @app.get("/api/projects/{name}/runs/{run}/figures/{file}")
    def figure(request: Request, name: str, run: str, file: str) -> FileResponse:
        if not FIGURE_RE.fullmatch(file):
            raise HTTPException(status_code=400, detail="Nombre de figura no válido.")
        f = run_dir(request, name, run) / "figures" / file
        if not f.is_file():
            raise HTTPException(status_code=404, detail="No existe la figura.")
        return FileResponse(f)

    dist = web_dist()
    if dist is not None:
        app.mount("/assets", StaticFiles(directory=dist / "assets"), name="assets")

        @app.get("/{path:path}", include_in_schema=False)
        def spa(path: str) -> FileResponse:
            if path.startswith("api/") or "\x00" in path:
                raise HTTPException(status_code=404 if path.startswith("api/") else 400, detail="No existe.")
            f = (dist / path).resolve()
            if path and f.is_file() and f.is_relative_to(dist):
                return FileResponse(f)
            return FileResponse(dist / "index.html")

    return app
