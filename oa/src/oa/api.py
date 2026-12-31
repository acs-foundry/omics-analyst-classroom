"""API local de Omics-analyst (T05). Solo escucha en 127.0.0.1; todo el cálculo lo hace el pool de workers R."""

from __future__ import annotations

import csv
import hashlib
import io
import json
import math
import os
import re
import secrets
import shutil
import subprocess
import tempfile
import threading
import time
import urllib.parse
import uuid
import zipfile
from collections.abc import Iterator
from pathlib import Path
from typing import Any, Literal

import pyarrow.parquet as pq
import yaml
from fastapi import FastAPI, File, Form, HTTPException, Request, UploadFile
from fastapi.responses import FileResponse, JSONResponse, RedirectResponse, StreamingResponse
from fastapi.staticfiles import StaticFiles
from pydantic import BaseModel, Field
from starlette.middleware.trustedhost import TrustedHostMiddleware

from oa import __version__, timer
from oa.engine import EngineError
from oa.workers import PROTOCOL_VERSION, WorkerPool

# Cadena de procesado tipo MetaboAnalyst: cada paso toma la salida del anterior que exista; los análisis, la del
# último paso de procesado.
PROCESSING_ORDER = ["edit", "filter", "mfilter", "missing", "norm"]
STEP_RE = re.compile(r"^[A-Za-z][A-Za-z0-9_]{0,63}$")

ALLOWED_EXTENSIONS = {
    ".csv",
    ".tsv",
    ".txt",
    ".xlsx",
    ".qza",
    ".biom",
    ".yaml",
    ".parquet",
    ".zip",
    ".h5ad",
    ".rds",
    ".geojson",
    ".json",
    ".tif",
    ".tiff",
    ".czi",
    ".png",
    ".jpg",
    ".jpeg",
}
ARTIFACT_RE = re.compile(r"^[A-Za-z0-9_]+__[A-Za-z0-9_.-]+\.(geojson|json|csv|yaml|yml|txt)$")
MAX_UPLOAD_BYTES = 2 * 1024**3
NAME_RE = r"^[a-z0-9][a-z0-9_-]{0,63}$"
RUN_RE = re.compile(r"^[0-9]{8}-[0-9]{6}-[0-9a-f]{6}$")
RESULT_RE = re.compile(r"^[A-Za-z0-9_]+__[A-Za-z0-9_]+\.parquet$")
FIGURE_RE = re.compile(r"^[A-Za-z0-9_]+__[A-Za-z0-9_.-]+\.(svg|png|pdf|json|tiff)$")
# nombres reales de exportación («260211-LFQ_Filtradas (1).xlsx», tildes): sin barras ni nombres ocultos
UPLOAD_NAME_RE = re.compile(r"^\w[\w.() \[\],+-]{0,200}$")


class NewProject(BaseModel):
    name: str = Field(pattern=NAME_RE)
    organism: str = Field(pattern=r"^(human|mouse|pig|rat|other|humano|raton|cerdo|rata|otro)$")
    sensitivity: str | None = Field(default=None, pattern=r"^(internal|clinical)$")
    data_tier: str | None = Field(
        default=None, pattern=r"^(public_repository_l1|internal_preclinical|clinical_anon_l2)$"
    )
    domain: str = Field(default="oa", pattern=r"^(oa|la|ma)$")


class RolesChange(BaseModel):
    columns: dict[str, str] | None = None
    prior_state: dict[str, str] | None = None
    confirm_all: bool = False


class StepRequest(BaseModel):
    module: str = Field(pattern=r"^[a-z][a-z0-9_]*$")
    params: dict[str, Any] = Field(default_factory=dict)
    # paso del que cuelga (p. ej. el enriquecimiento cuelga del diferencial); si no, del último paso de procesado
    input: str | None = Field(default=None, pattern=r"^[A-Za-z][A-Za-z0-9_]{0,63}$")


class RenderRequest(BaseModel):
    step: str = Field(pattern=r"^[A-Za-z0-9_]+$")
    figure: str = Field(pattern=r"^[A-Za-z0-9_.-]+$")
    format: str = Field(default="png", pattern=r"^(png|tiff|svg|pdf)$")
    dpi: int = Field(default=300, ge=72, le=600)
    width_mm: float = Field(default=120, ge=40, le=400)
    preset: str | None = Field(default=None, pattern=r"^[a-z_]+$")
    palette: str | None = Field(default=None, pattern=r"^[a-z_]+$")


class ReportRequest(BaseModel):
    format: str = Field(default="html", pattern=r"^(html|docx)$")


class PptxRequest(BaseModel):
    figures: list[str] | None = None


class RootRequest(BaseModel):
    path: str = Field(max_length=4096)
    allow_custom: bool = False


class PasteTableRequest(BaseModel):
    text: str = Field(min_length=3, max_length=20_000_000)
    filename: str = Field(default="pasted_table.tsv", max_length=120)
    layer: str = Field(
        pattern=r"^(proteomica|metabolomica|transcriptomica|microbioma|bioensayo|clinica|imagen|single_cell)$"
    )
    format: str = Field(default="table", pattern=r"^[a-z0-9_]+$")
    orientation: str = Field(default="auto", pattern=r"^(auto|features_rows|samples_rows)$")
    block: str | None = Field(default=None, pattern=r"^[a-z0-9_]{1,40}$")
    raw_only: bool = False


class DemoRequest(BaseModel):
    demo_id: str = Field(pattern=r"^(proteomics_4g|metabolomics_qc|rnaseq_counts|microbiome|multiomics_2block)$")


class PathcraftRequest(BaseModel):
    contrast: str = Field(default="", max_length=200)
    step: str = Field(default="", pattern=r"^([A-Za-z][A-Za-z0-9_]{0,63})?$")
    steps: list[str] = Field(default_factory=list, max_length=8)
    organ: str = Field(default="", pattern=r"^[a-z_]{0,40}$")
    analyze: bool = False
    edges: bool = False


class CraftbioKbRequest(BaseModel):
    mode: str = Field(default="own", pattern=r"^(repository|own)$")
    study_id: str = Field(default="", max_length=120)
    title: str = Field(default="", max_length=240)
    preset: str = Field(default="human-plasma-ckd", pattern=r"^[a-z0-9_-]{2,64}$")
    accession: str = Field(default="", max_length=120)
    contrast: str = Field(default="", max_length=200)
    step: str = Field(default="", pattern=r"^([A-Za-z][A-Za-z0-9_]{0,63})?$")
    organ: str = Field(default="", pattern=r"^[a-z_]{0,40}$")
    disease: str = Field(default="", max_length=120)
    comorbidities: str = Field(default="", max_length=240)
    control: str = Field(default="", pattern=r"^[a-z_]{0,40}$")
    subregion: str = Field(default="", max_length=80)
    dry_run: bool = False
    staging_dir: str = Field(default="", max_length=512)
    capsule: str = Field(default="", max_length=160)
    result_sha256: str = Field(default="", max_length=64)
    publication_status: str = Field(default="validado_no_publicado", pattern=r"^(validado_no_publicado|publicado)$")


class KbMetricRequest(BaseModel):
    metric_id: str = Field(pattern=r"^[a-z0-9_]{2,80}$")
    scope: str | None = Field(default=None, pattern=r"^(all|public_only|layer2_only)$")
    max_rows: int = Field(default=200, ge=1, le=1000)


class KbSqlRequest(BaseModel):
    query: str = Field(min_length=6, max_length=10_000)
    scope: str = Field(default="all", pattern=r"^(all|public_only|layer2_only)$")
    max_rows: int = Field(default=200, ge=1, le=1000)


class HubCampaignRequest(BaseModel):
    id: str = Field(pattern=r"^[A-Za-z0-9][A-Za-z0-9_-]{0,63}$")
    title: str = Field(min_length=2, max_length=200)
    disease: str = Field(default="", max_length=120)
    species: str = Field(default="", max_length=120)
    status: str = Field(default="active", pattern=r"^(active|paused|completed|archived)$")


class HubHypothesisRequest(BaseModel):
    campaign: str = Field(pattern=r"^[A-Za-z0-9][A-Za-z0-9_-]{0,63}$")
    statement: str = Field(min_length=3, max_length=800)
    status: str = Field(default="proposed", pattern=r"^(proposed|testing|supported|refuted|inconclusive)$")
    targets: str = Field(default="", max_length=400)
    evidence: str = Field(default="", max_length=800)


class HubDmtaRequest(BaseModel):
    campaign: str = Field(pattern=r"^[A-Za-z0-9][A-Za-z0-9_-]{0,63}$")
    candidate: str = Field(min_length=1, max_length=160)
    modality: str = Field(default="small_molecule", max_length=64)
    tool: str = Field(default="ChemCraft", max_length=64)
    metric: str = Field(default="IC50_uM", max_length=64)
    predicted: float | None = None
    measured: float | None = None
    outcome: str = Field(default="testing", max_length=64)
    run_ref: str = Field(default="", max_length=160)
    notes: str = Field(default="", max_length=800)


class HubMetaRequest(BaseModel):
    scope: str = Field(default="all", pattern=r"^(all|public_only|layer2_only)$")
    min_studies: int = Field(default=2, ge=2, le=50)
    filter: str = Field(default="", max_length=64)
    limit: int = Field(default=100, ge=1, le=500)


class HubDossierRequest(BaseModel):
    campaign: str = Field(pattern=r"^[A-Za-z0-9][A-Za-z0-9_-]{0,63}$")
    scope: str = Field(default="all", pattern=r"^(all|public_only|layer2_only)$")


class HubLaunchRequest(BaseModel):
    app: str = Field(pattern=r"^[a-z0-9_-]{2,40}$")


class LabKbCommitRequest(BaseModel):
    step: str = Field(pattern=r"^[A-Za-z][A-Za-z0-9_]{0,63}$")
    study_id: str = Field(min_length=2, max_length=120)
    title: str = Field(default="", max_length=240)
    notes: str = Field(default="", max_length=1000)
    # DEC-4c275021: knowledge/experiments es KB común; solo se escribe en el staging de la cápsula, con procedencia.
    staging_dir: str = Field(default="", max_length=512)
    capsule: str = Field(default="", max_length=256)
    result_sha256: str = Field(default="", pattern=r"^([0-9a-fA-F]{64})?$")
    publication_status: Literal["validado_no_publicado", "publicado"] = "validado_no_publicado"


def _is_common_kb_dir(path: str) -> bool:
    """True si `path` es (o no se puede demostrar que no es) parte de `$CRAFT_DATA_DIR/knowledge`.

    Exige ruta absoluta; `realpath` resuelve symlinks, `..` y `//` incluso con cola inexistente. Falla cerrado.
    """
    if not os.path.isabs(path):
        return True
    roots = [Path.home() / "Datos" / "CraftBio" / "knowledge"]
    craft = os.environ.get("CRAFT_DATA_DIR", "").strip()
    if craft:
        if not os.path.isabs(craft):
            return True
        roots.append(Path(craft) / "knowledge")
    real = Path(os.path.realpath(path))
    return any(real == r or real.is_relative_to(r) for r in (Path(os.path.realpath(x)) for x in roots))


CRAFTBIO_DESKTOP_APPS: dict[str, tuple[str, ...]] = {
    "pathcraft": ("pathcraft", "PathCraft"),
    "chemcraft": ("chemcraft", "ChemCraft"),
    "dockcraft": ("dockcraft", "DockCraft"),
    "admetcraft": ("admetcraft", "AdmetCraft"),
    "biomolcraft": ("biomolcraft", "BiomolCraft"),
    "seqcraft": ("seqcraft", "SeqCraft"),
    "genecraft": ("genecraft", "GeneCraft"),
    "vectorcraft": ("vectorcraft", "VectorCraft"),
    "deckcraft": ("deckcraft", "DeckCraft"),
    "wordcraft": ("wordcraft", "WordCraft"),
}


class RunRequest(BaseModel):
    motivo: str | None = None


class Job:
    def __init__(self) -> None:
        self.events: list[dict[str, Any]] = []
        self.done = False
        self.cond = threading.Condition()

    def push(self, ev: dict[str, Any], final: bool = False) -> None:
        with self.cond:
            self.events.append(ev)
            self.done = self.done or final
            self.cond.notify_all()


def _save_upload(upload: Any, dest: Path, limit: int, detail: str = "El fichero supera el tamaño máximo.") -> None:
    """Guarda una subida por trozos de 1 MiB en `dest` (crea su carpeta) y da 413 si pasa de `limit` bytes."""
    dest.parent.mkdir(parents=True, exist_ok=True)
    size = 0
    with dest.open("wb") as out:
        while chunk := upload.file.read(1024 * 1024):
            size += len(chunk)
            if size > limit:
                raise HTTPException(status_code=413, detail=detail)
            out.write(chunk)


def _is_sig(q: Any, alpha: float = 0.05) -> bool:
    """FDR < alpha; 0 (subdesbordamiento en efectos fuertes) es significativa y NA no lo es."""
    return q is not None and not (isinstance(q, float) and math.isnan(q)) and float(q) < alpha


def _pearson(x: list[float], y: list[float]) -> float | None:
    n = len(x)
    if n < 3:
        return None
    mx, my = sum(x) / n, sum(y) / n
    sxy = sum((a - mx) * (b - my) for a, b in zip(x, y, strict=True))
    sxx = sum((a - mx) ** 2 for a in x)
    syy = sum((b - my) ** 2 for b in y)
    return round(sxy / math.sqrt(sxx * syy), 6) if sxx > 0 and syy > 0 else None


def _find_bin(name: str, env_var: str) -> str:
    cand = os.environ.get(env_var) or shutil.which(name) or str(Path.home() / ".local" / "bin" / name)
    if not cand or not Path(cand).is_file():
        raise HTTPException(status_code=503, detail=f"No se encuentra el binario '{name}' ({env_var} o ~/.local/bin).")
    return cand


def _run_craftbiod(args: list[str], timeout: int = 30) -> Any:
    exe = _find_bin("craftbiod", "OA_CRAFTBIOD_BIN")
    try:
        proc = subprocess.run([exe, *args], capture_output=True, text=True, timeout=timeout, check=False)
    except subprocess.TimeoutExpired as exc:
        raise HTTPException(status_code=504, detail="craftbiod excedió el tiempo máximo de respuesta.") from exc
    if proc.returncode != 0:
        msg = (proc.stderr or proc.stdout or "Error en craftbiod").strip().splitlines()
        raise HTTPException(status_code=400, detail=" ".join(msg[-4:]))
    raw = proc.stdout.strip()
    try:
        return json.loads(raw)
    except ValueError:
        return {"raw": raw}


SESSION_COOKIE = "oa_session"
ALLOWED_HOSTS = ["127.0.0.1", "localhost"]


def _session_credentials(request: Request) -> list[str]:
    """Todas las credenciales presentadas (cookie, X-OA-Token, Bearer): vale cualquiera que coincida."""
    found: list[str] = []
    cookie_tok = request.cookies.get(SESSION_COOKIE)
    if cookie_tok:
        found.append(cookie_tok)
    hdr_tok = request.headers.get("x-oa-token")
    if hdr_tok:
        found.append(hdr_tok.strip())
    auth = request.headers.get("authorization", "")
    if auth.lower().startswith("bearer "):
        found.append(auth[7:].strip())
    return found


def _token_matches(supplied: str, token: str) -> bool:
    return secrets.compare_digest(supplied.encode("utf-8", "surrogateescape"), token.encode("utf-8"))


def _origin_is_local(origin: str, port: int | None) -> bool:
    parsed = urllib.parse.urlparse(origin)
    if parsed.scheme not in {"http", "https"} or parsed.hostname not in {"127.0.0.1", "localhost"}:
        return False
    try:
        origin_port = parsed.port or (443 if parsed.scheme == "https" else 80)
    except ValueError:
        return False
    return port is None or origin_port == port


def serve_config(port: int = 8765) -> dict[str, Any]:
    """Configuración de uvicorn: siempre 127.0.0.1 (regla 22). No hay opción para escuchar en la red."""
    return {"host": "127.0.0.1", "port": port}


def create_app(
    projects_root: Path,
    pool: WorkerPool,
    max_upload_bytes: int = MAX_UPLOAD_BYTES,
    session_token: str | None = None,
    port: int | None = None,
) -> FastAPI:
    start_root = Path(projects_root).resolve()
    start_root.mkdir(parents=True, exist_ok=True)
    state: dict[str, Any] = {"root": start_root, "custom_roots": set()}  # carpeta de proyectos activa
    running: dict[str, dict[str, float]] = {}  # proyecto -> trabajo -> inicio (cronómetro en vivo)
    jobs: dict[str, Job] = {}
    token = session_token or secrets.token_urlsafe(32)
    app = FastAPI(title="Omics-analyst", version=__version__, docs_url=None, redoc_url=None, openapi_url=None)
    app.state.session_token = token

    @app.middleware("http")
    async def session_security_middleware(request: Request, call_next: Any) -> Any:
        path = request.url.path
        if request.method == "GET" and not path.startswith("/api/") and "token" in request.query_params:
            supplied = request.query_params.get("token", "")
            if not _token_matches(supplied, token):
                return JSONResponse(status_code=403, content={"detail": "Token de sesión no válido."})
            kept = [(k, v) for k, v in request.query_params.multi_items() if k != "token"]
            clean = path + (f"?{urllib.parse.urlencode(kept)}" if kept else "")
            resp = RedirectResponse(url=clean, status_code=303)
            resp.set_cookie(SESSION_COOKIE, token, httponly=True, samesite="strict", path="/")
            return resp
        if path.startswith("/api/") and path != "/api/health":
            origin = request.headers.get("origin")
            own_port = port
            if own_port is None:  # sin puerto explícito (tests): el de la cabecera Host
                host_port = urllib.parse.urlparse("//" + request.headers.get("host", "")).port
                own_port = host_port or 80
            if (
                request.method in {"POST", "PUT", "DELETE", "PATCH"}
                and origin
                and not _origin_is_local(origin, own_port)
            ):
                return JSONResponse(status_code=403, content={"detail": "Origen no permitido."})
            if not any(_token_matches(c, token) for c in _session_credentials(request)):
                resp401 = JSONResponse(
                    status_code=401,
                    content={"detail": "Sesión web no autenticada. Abre la web con `oa abrir` (o el lanzador)."},
                )
                if request.cookies.get(SESSION_COOKIE):
                    resp401.delete_cookie(SESSION_COOKIE, path="/")  # cookie obsoleta de un arranque anterior
                return resp401
        return await call_next(request)

    app.add_middleware(TrustedHostMiddleware, allowed_hosts=ALLOWED_HOSTS)

    profile_name = os.environ.get("OA_PROFILE", "").strip().lower()
    startup_profile: dict[str, Any] | None = pool.call("oa_profile_info", {}) if profile_name else None
    if startup_profile is not None and not startup_profile.get("active"):
        raise RuntimeError(f"El perfil '{profile_name}' no está activo.")
    app.state.profile = startup_profile

    def call(fn: str, args: dict[str, Any]) -> Any:
        try:
            return pool.call(fn, args)
        except EngineError as exc:
            raise HTTPException(status_code=400, detail=str(exc)) from exc

    def active_profile() -> dict[str, Any] | None:
        return startup_profile

    def project_dir(name: str) -> Path:
        if not re.fullmatch(NAME_RE, name):
            raise HTTPException(status_code=400, detail="Nombre de proyecto no válido.")
        d = state["root"] / name
        if not (d / "project.yaml").is_file():
            raise HTTPException(status_code=404, detail=f"No existe el proyecto {name}.")
        return d

    def run_dir(name: str, run: str) -> Path:
        if not RUN_RE.fullmatch(run):
            raise HTTPException(status_code=400, detail="Identificador de run no válido.")
        d = project_dir(name) / "runs" / run
        if not d.is_dir():
            raise HTTPException(status_code=404, detail="No existe el run.")
        return d

    # ------------------------------------------------------------------ catálogo
    @app.get("/api/health")
    def health() -> dict[str, Any]:
        return {"ok": True, "version": __version__, "protocol": PROTOCOL_VERSION}

    @app.get("/api/profile")
    def profile() -> Any:
        return active_profile() or call("oa_profile_info", {})

    @app.get("/api/modules")
    def modules(
        domain: str = "",
        include_experimental: bool = False,
        include_deprecated: bool = False,
    ) -> Any:
        return call(
            "oa_modules",
            {
                "include_hidden": False,
                "domain": domain,
                "include_experimental": include_experimental,
                "include_deprecated": include_deprecated,
            },
        )

    @app.get("/api/catalog")
    def catalog(
        domain: str = "",
        include_experimental: bool = False,
        include_deprecated: bool = False,
    ) -> Any:
        res = call(
            "oa_catalog",
            {
                "domain": domain,
                "include_experimental": include_experimental,
                "include_deprecated": include_deprecated,
            },
        )
        return res if isinstance(res, list) else []

    @app.get("/api/styles")
    def styles() -> Any:
        return call("oa_styles", {})

    @app.get("/api/modules/{module_id}")
    def module_info(module_id: str) -> Any:
        if not re.fullmatch(r"[a-z][a-z0-9_]*", module_id):
            raise HTTPException(status_code=400, detail="Identificador de módulo no válido.")
        return call("oa_module_info", {"id": module_id})

    @app.get("/api/recipes")
    def recipe_templates() -> Any:
        return call("oa_recipe_templates", {})

    @app.get("/api/recipes/{recipe_id}")
    def recipe_template(recipe_id: str) -> Any:
        if not re.fullmatch(r"[a-z][a-z0-9_]*", recipe_id):
            raise HTTPException(status_code=400, detail="Identificador de receta no válido.")
        return call("oa_recipe_template", {"id": recipe_id})

    # ------------------------------------------------------------------ proyectos
    @app.get("/api/projects")
    def list_projects() -> list[str]:
        return sorted(p.parent.name for p in state["root"].glob("*/project.yaml"))

    @app.get("/api/projects-meta")
    def list_projects_meta(domain: str = "") -> list[dict[str, Any]]:
        out: list[dict[str, Any]] = []
        for pf in sorted(state["root"].glob("*/project.yaml")):
            meta = yaml.safe_load(pf.read_text(encoding="utf-8")) or {}
            dom = str(meta.get("domain", "oa"))
            if domain and dom != domain:
                continue
            out.append(
                {
                    "name": pf.parent.name,
                    "domain": dom,
                    "organism": meta.get("organism"),
                    "sensitivity": meta.get("sensitivity"),
                    "data_tier": meta.get("data_tier"),
                }
            )
        return out

    @app.post("/api/projects", status_code=201)
    def new_project(body: NewProject) -> dict[str, Any]:
        prof = active_profile()
        if prof is not None:
            if body.domain != "oa":
                raise HTTPException(status_code=400, detail=f"Dominio fuera del perfil {prof['id']}: {body.domain}")
            if body.sensitivity == "clinical" or body.data_tier == "clinical_anon_l2":
                raise HTTPException(status_code=400, detail=f"Datos clínicos no permitidos en el perfil {prof['id']}.")
        args: dict[str, Any] = {
            "path": str(state["root"] / body.name),
            "organism": body.organism,
            "domain": body.domain,
        }
        if prof is not None:
            args["sensitivity"] = "internal"
            if body.data_tier:
                args["data_tier"] = body.data_tier
        else:
            if body.sensitivity:
                args["sensitivity"] = body.sensitivity
            if body.data_tier:
                args["data_tier"] = body.data_tier
        call("oa_project_init", args)
        return {"name": body.name, "domain": body.domain}

    @app.get("/api/projects/{name}")
    def get_project(name: str) -> Any:
        return call("oa_read_project", {"path": str(project_dir(name))})

    @app.post("/api/projects/{name}/files", status_code=201)
    def upload(
        name: str,
        file: UploadFile = File(...),  # noqa: B008 — patrón de FastAPI
        layer: str = Form(...),
        format: str = Form("table"),
        block: str | None = Form(None),
        orientation: str = Form("auto"),
        pd_columns: str = Form("abundance"),
        galaxy_provenance: UploadFile | None = File(None),  # noqa: B008
        hgnc_table: UploadFile | None = File(None),  # noqa: B008
        probe_map: UploadFile | None = File(None),  # noqa: B008
        cel_control: UploadFile | None = File(None),  # noqa: B008
    ) -> Any:
        d = project_dir(name)
        fname = file.filename or ""
        if not UPLOAD_NAME_RE.fullmatch(fname) or "/" in fname or "\\" in fname:
            raise HTTPException(status_code=400, detail="Nombre de fichero no válido.")
        prof = active_profile()
        allowed_exts = (
            {e.lower() for e in (prof.get("limits") or {}).get("allowed_extensions", [])}
            if prof is not None
            else ALLOWED_EXTENSIONS
        )
        if Path(fname).suffix.lower() not in allowed_exts:
            raise HTTPException(status_code=415, detail=f"Extensión no admitida: {Path(fname).suffix}")
        if prof is not None:
            if layer not in (prof.get("layers") or []):
                raise HTTPException(status_code=400, detail=f"Capa fuera del perfil {prof['id']}: {layer}")
            if format not in (prof.get("formats") or []):
                raise HTTPException(status_code=400, detail=f"Formato fuera del perfil {prof['id']}: {format}")
        tmp_dir = Path(tempfile.mkdtemp(prefix=".upload-", dir=d))
        try:
            dest = tmp_dir / fname
            _save_upload(file, dest, max_upload_bytes)
            timer.mark_upload(d)
            args: dict[str, Any] = {
                "project": str(d),
                "file": str(dest),
                "layer": layer,
                "format": format,
                "orientation": orientation,
            }
            if block:
                args["block"] = block
            if format == "pd":
                args["pd_columns"] = pd_columns
            if galaxy_provenance is not None and galaxy_provenance.filename:
                prov_dest = tmp_dir / "_galaxy" / "galaxy_provenance.json"
                _save_upload(galaxy_provenance, prov_dest, 1024 * 1024, "La procedencia de Galaxy supera 1 MiB.")
                args["galaxy_provenance"] = str(prov_dest)
            # galaxy_rma: tablas auxiliares (la de HGNC puede ser grande: mismo tope que el fichero principal)
            for key, extra in (("hgnc_table", hgnc_table), ("probe_map", probe_map), ("cel_control", cel_control)):
                if extra is not None and extra.filename:
                    if not UPLOAD_NAME_RE.fullmatch(extra.filename) or "/" in extra.filename or "\\" in extra.filename:
                        raise HTTPException(status_code=400, detail="Nombre de fichero no válido.")
                    extra_dest = tmp_dir / f"_{key}" / extra.filename  # subcarpeta por clave: sin choques de nombre
                    _save_upload(extra, extra_dest, max_upload_bytes)
                    args[key] = str(extra_dest)
            t0 = time.time()
            try:
                return call("oa_import", args)
            finally:
                timer.add_interval(d, t0, time.time())
        finally:
            shutil.rmtree(tmp_dir, ignore_errors=True)

    @app.post("/api/projects/{name}/raw-input", status_code=201)
    def upload_raw_input(
        name: str,
        file: UploadFile = File(...),  # noqa: B008
    ) -> dict[str, Any]:
        """Guarda un fichero de entrada directamente en inputs/ (bioensayos, clínica, histología, .h5ad, etc.)."""
        d = project_dir(name)
        fname = file.filename or ""
        if not UPLOAD_NAME_RE.fullmatch(fname) or "/" in fname or "\\" in fname:
            raise HTTPException(status_code=400, detail="Nombre de fichero no válido.")
        if Path(fname).suffix.lower() not in ALLOWED_EXTENSIONS:
            raise HTTPException(status_code=415, detail=f"Extensión no admitida: {Path(fname).suffix}")
        in_dir = d / "inputs"
        in_dir.mkdir(exist_ok=True)
        dest = in_dir / fname
        size = 0
        with dest.open("wb") as out:
            while chunk := file.file.read(1024 * 1024):
                size += len(chunk)
                if size > max_upload_bytes:
                    dest.unlink(missing_ok=True)
                    raise HTTPException(status_code=413, detail="El fichero supera el tamaño máximo.")
                out.write(chunk)
        timer.mark_upload(d)
        return {"file": fname, "size_bytes": size}

    @app.post("/api/projects/{name}/paste", status_code=201)
    def paste_table(name: str, body: PasteTableRequest) -> Any:
        """Importa una tabla pegada directamente (TSV/CSV) desde portapapeles o formulario web."""
        d = project_dir(name)
        prof = active_profile()
        if prof is not None:
            if body.raw_only:
                raise HTTPException(status_code=400, detail=f"raw_only no está permitido en el perfil {prof['id']}.")
            if body.layer not in (prof.get("layers") or []):
                raise HTTPException(status_code=400, detail=f"Capa fuera del perfil {prof['id']}: {body.layer}")
            if body.format not in (prof.get("formats") or []):
                raise HTTPException(status_code=400, detail=f"Formato fuera del perfil {prof['id']}: {body.format}")
        raw_text = body.text.strip()
        if not raw_text:
            raise HTTPException(status_code=400, detail="El contenido pegado está vacío.")
        first_line = raw_text.splitlines()[0]
        default_ext = ".tsv" if "\t" in first_line else ".csv"
        fname = body.filename.strip() or f"pasted_table{default_ext}"
        if not UPLOAD_NAME_RE.fullmatch(fname) or "/" in fname or "\\" in fname:
            fname = f"pasted_table{default_ext}"
        if Path(fname).suffix.lower() not in {".csv", ".tsv", ".txt"}:
            fname = f"{Path(fname).stem}{default_ext}"
        if body.raw_only or body.layer in {"bioensayo", "clinica", "imagen", "single_cell"}:
            in_dir = d / "inputs"
            in_dir.mkdir(exist_ok=True)
            dest = in_dir / fname
            dest.write_text(raw_text + "\n", encoding="utf-8")
            timer.mark_upload(d)
            return {"file": fname, "raw_only": True, "rows": max(0, len(raw_text.splitlines()) - 1)}
        tmp_dir = Path(tempfile.mkdtemp(prefix=".paste-", dir=d))
        try:
            dest = tmp_dir / fname
            dest.write_text(raw_text + "\n", encoding="utf-8")
            timer.mark_upload(d)
            args: dict[str, Any] = {
                "project": str(d),
                "file": str(dest),
                "layer": body.layer,
                "format": body.format,
                "orientation": body.orientation,
            }
            if body.block:
                args["block"] = body.block
            t0 = time.time()
            try:
                return call("oa_import", args)
            finally:
                timer.add_interval(d, t0, time.time())
        finally:
            shutil.rmtree(tmp_dir, ignore_errors=True)

    @app.post("/api/projects/{name}/demo", status_code=201)
    def load_demo(name: str, body: DemoRequest) -> dict[str, Any]:
        """Carga en 1 clic uno de los datasets sintéticos reproducibles y confirma roles."""
        prof = active_profile()
        if prof is not None and body.demo_id != "metabolomics_qc":
            raise HTTPException(status_code=400, detail=f"Ejemplo fuera del perfil {prof['id']}: {body.demo_id}")
        d = project_dir(name)
        tmp_dir = Path(tempfile.mkdtemp(prefix=".demo-", dir=d))
        try:
            call("oa_write_synthetic_fixtures", {"dir": str(tmp_dir)})
            timer.mark_upload(d)
            t0 = time.time()
            try:
                if body.demo_id == "proteomics_4g":
                    call(
                        "oa_import",
                        {
                            "project": str(d),
                            "file": str(tmp_dir / "mixed_clinical_proteomics.csv"),
                            "layer": "proteomica",
                            "format": "mixed",
                            "orientation": "auto",
                        },
                    )
                elif body.demo_id == "metabolomics_qc":
                    call(
                        "oa_import",
                        {
                            "project": str(d),
                            "file": str(tmp_dir / "metaboanalyst_rows.csv"),
                            "layer": "metabolomica",
                            "format": "metaboanalyst",
                            "orientation": "auto",
                        },
                    )
                elif body.demo_id == "rnaseq_counts":
                    call(
                        "oa_import",
                        {
                            "project": str(d),
                            "file": str(tmp_dir / "counts_rnaseq.csv"),
                            "layer": "transcriptomica",
                            "format": "counts",
                            "orientation": "features_rows",
                        },
                    )
                    call(
                        "oa_import",
                        {
                            "project": str(d),
                            "file": str(tmp_dir / "counts_design.csv"),
                            "layer": "transcriptomica",
                            "format": "mixed",
                            "orientation": "auto",
                        },
                    )
                elif body.demo_id == "microbiome":
                    call(
                        "oa_import",
                        {
                            "project": str(d),
                            "file": str(tmp_dir / "microbiome_otu.tsv"),
                            "layer": "microbioma",
                            "format": "asv",
                            "orientation": "features_rows",
                        },
                    )
                    call(
                        "oa_import",
                        {
                            "project": str(d),
                            "file": str(tmp_dir / "microbiome_design.csv"),
                            "layer": "microbioma",
                            "format": "mixed",
                            "orientation": "auto",
                        },
                    )
                elif body.demo_id == "multiomics_2block":
                    call(
                        "oa_import",
                        {
                            "project": str(d),
                            "file": str(tmp_dir / "mixed_clinical_proteomics.csv"),
                            "layer": "proteomica",
                            "format": "mixed",
                            "orientation": "auto",
                        },
                    )
                    # Generar bloque de metabolómica pareado sobre las mismas 16 muestras S01..S16
                    met_path = tmp_dir / "paired_metabolomics.csv"
                    sample_ids = [f"S{i:02d}" for i in range(1, 17)]
                    rows_out = [["feature_id", *sample_ids]]
                    for m_i in range(1, 81):
                        vals: list[str] = []
                        for s_idx in range(16):
                            grp = s_idx // 4  # 0=WT, 1=Ob, 2=TrtA, 3=TrtB
                            base = 1000.0 + (m_i * 37 % 400)
                            shift = (450.0 if m_i <= 15 else (-320.0 if m_i <= 30 else 0.0)) if grp == 1 else 0.0
                            jitter = ((m_i * 17 + s_idx * 31) % 97) - 48.0
                            vals.append(f"{max(50.0, base + shift + jitter):.2f}")
                        rows_out.append([f"MET_{m_i:03d}", *vals])
                    with met_path.open("w", encoding="utf-8", newline="") as fh:
                        csv.writer(fh).writerows(rows_out)
                    call(
                        "oa_import",
                        {
                            "project": str(d),
                            "file": str(met_path),
                            "layer": "metabolomica",
                            "format": "table",
                            "block": "metabolomica",
                            "orientation": "features_rows",
                        },
                    )
                call("oa_confirm_roles", {"project": str(d), "confirm_all": True})
            finally:
                timer.add_interval(d, t0, time.time())
            return {"demo_id": body.demo_id, "summary": summary(name)}
        finally:
            shutil.rmtree(tmp_dir, ignore_errors=True)

    @app.get("/api/projects/{name}/hydration")
    def hydration(name: str) -> dict[str, Any]:
        """Estado hidratado para abrir proyectos creados por Web o MCP con receta y último run activos."""
        d = project_dir(name)
        rec_file = d / "recipe.yaml"
        rec = yaml.safe_load(rec_file.read_text(encoding="utf-8")) if rec_file.is_file() else {"steps": []}
        runs = list_runs(name)
        latest_run = runs[0]["run_id"] if runs else None
        man = None
        if latest_run:
            man_path = d / "runs" / latest_run / "manifest.json"
            if man_path.is_file():
                man = json.loads(man_path.read_text(encoding="utf-8"))
        steps = (rec or {}).get("steps") or []
        done_steps = [str(s["id"]) for s in steps if isinstance(s, dict) and s.get("id")]
        step_modules = {str(s["id"]): str(s.get("module", "")) for s in steps if isinstance(s, dict) and s.get("id")}
        return {
            "name": name,
            "summary": summary(name),
            "recipe": rec,
            "latest_run": latest_run,
            "runs_count": len(runs),
            "done_steps": done_steps,
            "step_modules": step_modules,
            "manifest": man,
        }

    @app.post("/api/projects/{name}/roles/confirm")
    def confirm_roles(name: str, body: RolesChange) -> Any:
        d = project_dir(name)
        if body.columns or body.prior_state:
            with tempfile.NamedTemporaryFile("w", suffix=".yaml", dir=d, delete=False, encoding="utf-8") as fh:
                yaml.safe_dump({"columns": body.columns or {}, "prior_state": body.prior_state or {}}, fh)
                roles_file = fh.name
            try:
                return call("oa_confirm_roles", {"project": str(d), "roles_file": roles_file})
            finally:
                Path(roles_file).unlink(missing_ok=True)
        return call("oa_confirm_roles", {"project": str(d), "confirm_all": True})

    @app.get("/api/roots")
    def roots() -> dict[str, Any]:
        """Carpetas de proyectos disponibles: las `omics_analyst/` de las cápsulas, personalizadas y la del arranque."""
        from oa.discovery import omics_folders, project_bases

        bases = project_bases()
        cand = sorted({start_root, state["root"], *state["custom_roots"], *omics_folders()})

        def label(p: Path) -> str:
            for b in bases:
                if p.is_relative_to(b):
                    rel = p.relative_to(b)
                    return str(rel.parent if rel.name == "omics_analyst" else rel) or str(p)
            return str(p)

        return {
            "current": str(state["root"]),
            "roots": [
                {"path": str(p), "label": label(p), "n_projects": len(list(p.glob("*/project.yaml")))} for p in cand
            ],
        }

    @app.put("/api/root")
    def set_root(body: RootRequest) -> dict[str, str]:
        from oa.discovery import omics_folders
        from oa.mcp_server import is_private

        p = Path(body.path).expanduser().resolve()
        if is_private(str(p)):
            raise HTTPException(status_code=403, detail="Carpeta en zona privada del FW: bloqueada por seguridad.")
        known = {start_root, state["root"], *state["custom_roots"], *omics_folders()}
        if p not in known:
            if not body.allow_custom:
                raise HTTPException(status_code=400, detail="Esa carpeta no es una carpeta de proyectos conocida.")
            if not p.is_dir():
                raise HTTPException(status_code=400, detail="La carpeta local indicada no existe.")
            state["custom_roots"].add(p)
        state["root"] = p
        return {"current": str(p)}

    @app.get("/api/craftbio/kb/ontology")
    def craftbio_kb_ontology() -> Any:
        return _run_craftbiod(["kb", "ontology", "show"])

    @app.post("/api/craftbio/kb/metric")
    def craftbio_kb_metric(body: KbMetricRequest) -> Any:
        args = ["kb", "metric", body.metric_id, "--max-rows", str(body.max_rows)]
        if body.scope:
            args.extend(["--scope", body.scope])
        return _run_craftbiod(args)

    @app.post("/api/craftbio/kb/sql")
    def craftbio_kb_sql(body: KbSqlRequest) -> Any:
        q = body.query.strip()
        if not q.upper().startswith(("SELECT", "WITH")):
            raise HTTPException(status_code=400, detail="Solo se permiten consultas SQL de lectura (SELECT / WITH).")
        return _run_craftbiod(["kb", "sql", q, "--scope", body.scope, "--max-rows", str(body.max_rows)])

    @app.get("/api/craftbio/kb/audit")
    def craftbio_kb_audit(limit: int = 20) -> Any:
        lim = max(1, min(limit, 100))
        return _run_craftbiod(["kb", "audit", "--limit", str(lim)])

    @app.get("/api/craftbio/literature")
    def craftbio_literature(q: str, coleccion: str = "", fuente: str = "", limit: int = 10) -> Any:
        query = q.strip()
        if len(query) < 2:
            raise HTTPException(status_code=400, detail="Introduce al menos 2 caracteres para buscar literatura.")
        args = ["kb", "literature", query, "--limit", str(max(1, min(limit, 50)))]
        if coleccion.strip():
            args.extend(["--coleccion", coleccion.strip()[:64]])
        if fuente in {"ficha", "pdf"}:
            args.extend(["--fuente", fuente])
        return _run_craftbiod(args, timeout=45)

    @app.get("/api/craftbio/hub/state")
    def craftbio_hub_state() -> Any:
        data = _run_craftbiod(["hub", "list"])
        if isinstance(data, dict):
            apps = []
            for key, cands in CRAFTBIO_DESKTOP_APPS.items():
                exe = next(
                    (
                        str(p)
                        for c in cands
                        for p in (shutil.which(c), Path.home() / ".local" / "bin" / c)
                        if p and Path(p).is_file()
                    ),
                    None,
                )
                apps.append({"id": key, "label": cands[1], "available": exe is not None})
            data["desktop_apps"] = apps
        return data

    @app.post("/api/craftbio/hub/campaigns")
    def craftbio_hub_create_campaign(body: HubCampaignRequest) -> Any:
        args = [
            "hub",
            "create-campaign",
            "--id",
            body.id,
            "--title",
            body.title,
            "--disease",
            body.disease,
            "--species",
            body.species,
            "--status",
            body.status,
        ]
        return _run_craftbiod(args)

    @app.post("/api/craftbio/hub/hypotheses")
    def craftbio_hub_add_hypothesis(body: HubHypothesisRequest) -> Any:
        args = [
            "hub",
            "add-hypothesis",
            "--campaign",
            body.campaign,
            "--statement",
            body.statement,
            "--status",
            body.status,
            "--targets",
            body.targets,
            "--evidence",
            body.evidence,
        ]
        return _run_craftbiod(args)

    @app.post("/api/craftbio/hub/dmta")
    def craftbio_hub_log_dmta(body: HubDmtaRequest) -> Any:
        args = [
            "hub",
            "log-dmta",
            "--campaign",
            body.campaign,
            "--candidate",
            body.candidate,
            "--modality",
            body.modality,
            "--tool",
            body.tool,
            "--metric",
            body.metric,
            "--outcome",
            body.outcome,
            "--run-ref",
            body.run_ref,
            "--notes",
            body.notes,
        ]
        if body.predicted is not None:
            args.extend(["--predicted", str(body.predicted)])
        if body.measured is not None:
            args.extend(["--measured", str(body.measured)])
        return _run_craftbiod(args)

    @app.post("/api/craftbio/hub/meta")
    def craftbio_hub_meta(body: HubMetaRequest) -> Any:
        args = [
            "hub",
            "meta",
            "--scope",
            body.scope,
            "--min-studies",
            str(body.min_studies),
            "--limit",
            str(body.limit),
        ]
        if body.filter.strip():
            args.extend(["--filter", body.filter.strip()])
        return _run_craftbiod(args, timeout=60)

    @app.post("/api/craftbio/hub/dossier")
    def craftbio_hub_dossier(body: HubDossierRequest) -> Any:
        return _run_craftbiod(["hub", "dossier", "--campaign", body.campaign, "--scope", body.scope], timeout=60)

    @app.post("/api/craftbio/hub/launch")
    def craftbio_hub_launch(body: HubLaunchRequest) -> dict[str, Any]:
        cands = CRAFTBIO_DESKTOP_APPS.get(body.app)
        if not cands:
            raise HTTPException(status_code=400, detail=f"Aplicación no permitida: {body.app}")
        exe = next(
            (
                str(p)
                for c in cands
                for p in (shutil.which(c), Path.home() / ".local" / "bin" / c)
                if p and Path(p).is_file()
            ),
            None,
        )
        if not exe:
            raise HTTPException(status_code=404, detail=f"Binario no instalado localmente para {cands[1]}.")
        subprocess.Popen(
            [exe],
            start_new_session=True,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
        )
        return {"launched": True, "app": body.app, "label": cands[1]}

    @app.post("/api/projects/{name}/runs/{run}/lab-kb")
    def commit_lab_kb(name: str, run: str, body: LabKbCommitRequest) -> dict[str, Any]:
        """Prepara en el staging de la cápsula la ficha wet-lab (incluye resultados negativos) con procedencia.

        DEC-4c275021: `knowledge/experiments` es KB común; este endpoint nunca escribe allí. Exige `staging_dir`
        (o `FW_KB_STAGING_DIR`) absoluto y fuera de `$CRAFT_DATA_DIR/knowledge`, y `capsule` (o `FW_CAPSULE` /
        `CRAFTBIO_CAPSULE`). La promoción a la KB común la hace fw tras la confirmación de SM.
        """
        stage = body.staging_dir.strip() or os.environ.get("FW_KB_STAGING_DIR", "").strip()
        capsule = (
            body.capsule.strip()
            or os.environ.get("FW_CAPSULE", "").strip()
            or os.environ.get("CRAFTBIO_CAPSULE", "").strip()
        )
        if not stage:
            raise HTTPException(
                status_code=400,
                detail="Falta staging_dir (o FW_KB_STAGING_DIR): la KB común no se escribe directo (DEC-4c275021).",
            )
        if not os.path.isabs(stage):
            raise HTTPException(status_code=400, detail="staging_dir debe ser una ruta absoluta.")
        if _is_common_kb_dir(stage):
            raise HTTPException(
                status_code=400,
                detail="staging_dir no puede estar dentro de la KB común (knowledge/): usa el staging de la cápsula.",
            )
        if not capsule:
            raise HTTPException(
                status_code=400,
                detail="Procedencia obligatoria: indica capsule (o FW_CAPSULE / CRAFTBIO_CAPSULE).",
            )
        d = run_dir(name, run)
        res_dir = d / "results"
        matched = sorted(p for p in res_dir.glob(f"{body.step}__*.parquet") if p.is_file())
        if not matched:
            raise HTTPException(status_code=404, detail=f"No hay tablas Parquet para el paso '{body.step}'.")
        tables: dict[str, list[dict[str, Any]]] = {}
        digests: dict[str, str] = {}
        for p in matched:
            t = pq.read_table(p)
            tables[p.stem] = [{k: _json_value(v) for k, v in r.items()} for r in t.slice(0, 2000).to_pylist()]
            digests[p.name] = hashlib.sha256(p.read_bytes()).hexdigest()
        # result_sha256 por defecto: resumen de los hashes de todas las tablas del paso (una línea `nombre  sha`)
        step_sha = hashlib.sha256("".join(f"{n}  {h}\n" for n, h in sorted(digests.items())).encode()).hexdigest()
        result_sha = body.result_sha256.strip().lower() or step_sha
        if result_sha != step_sha and result_sha not in digests.values():
            raise HTTPException(
                status_code=400, detail="result_sha256 no corresponde a ninguna salida del paso exportado."
            )
        out_dir = Path(os.path.realpath(stage))
        out_dir.mkdir(parents=True, exist_ok=True)
        safe_study = re.sub(r"[^A-Za-z0-9_-]+", "_", body.study_id.strip())[:80] or "lab_study"
        out_path = out_dir / f"{safe_study}_{run}.json"
        card = {
            "schema": "craftbio.lab_analyst_kb_card.v1",
            "layer": "layer2_own_lab_experiment",
            "study_id": body.study_id.strip(),
            "title": body.title.strip() or f"{name} · {body.step}",
            "project": name,
            "run_id": run,
            "step": body.step,
            "notes": body.notes.strip(),
            "sha256": digests,
            "provenance": {
                "source_capsule": capsule,
                "run_id": run,
                "result_sha256": result_sha,
                "promoted_utc": time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime()),
                "publication_status": body.publication_status,
            },
            "tables": tables,
        }
        payload = json.dumps(card, indent=2, ensure_ascii=False)
        out_path.write_text(payload, encoding="utf-8")
        return {
            "saved": True,
            "path": str(out_path),
            "study_id": card["study_id"],
            "n_tables": len(tables),
            "result_sha256": result_sha,
            "staging": True,
            "card_sha256": hashlib.sha256(payload.encode("utf-8")).hexdigest(),
        }

    @app.get("/api/kb")
    def kb_info() -> dict[str, Any]:
        """Colecciones de la KB de PathCraft (solo lectura) para la página de enriquecimiento."""
        if active_profile() is not None:
            raise HTTPException(status_code=404, detail="No existe.")
        return {"available": False, "reason": "No disponible en el perfil classroom."}

    @app.get("/api/projects/{name}/summary")
    def summary(name: str) -> dict[str, Any]:
        """Resumen tipo «Data integrity check» leído de los Parquet del proyecto (sin pasar por R)."""
        return build_summary(project_dir(name))

    @app.get("/api/projects/{name}/samples")
    def samples(name: str) -> list[dict[str, Any]]:
        d = project_dir(name)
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
    def features(name: str, q: str = "", limit: int = 200) -> list[dict[str, str]]:
        d = project_dir(name)
        out: list[dict[str, str]] = []
        for f in sorted((d / "data").glob("*/features.parquet")):
            for fid in pq.read_table(f).column("feature_id").to_pylist():
                if q.lower() in str(fid).lower():
                    out.append({"block": f.parent.name, "feature_id": str(fid)})
                    if len(out) >= limit:
                        return out
        return out

    @app.get("/api/projects/{name}/validate")
    def validate(name: str) -> Any:
        return call("oa_validate", {"project": str(project_dir(name))})

    @app.get("/api/projects/{name}/recipe")
    def get_recipe(name: str) -> Any:
        return yaml.safe_load((project_dir(name) / "recipe.yaml").read_text(encoding="utf-8"))

    @app.put("/api/projects/{name}/recipe")
    def put_recipe(name: str, recipe: dict[str, Any]) -> dict[str, bool]:
        d = project_dir(name)
        (d / "recipe.yaml").write_text(yaml.safe_dump(recipe, sort_keys=False, allow_unicode=True), encoding="utf-8")
        return {"ok": True}

    def read_recipe(d: Path) -> dict[str, Any]:
        return read_recipe_file(d)

    def write_recipe(d: Path, rec: dict[str, Any]) -> None:
        write_recipe_file(d, rec)

    def rechain(steps: list[dict[str, Any]]) -> list[dict[str, Any]]:
        return rechain_steps(steps)

    @app.put("/api/projects/{name}/steps/{step_id}", status_code=202)
    def upsert_step(name: str, step_id: str, body: StepRequest) -> dict[str, str]:
        if not STEP_RE.fullmatch(step_id):
            raise HTTPException(status_code=400, detail="Identificador de paso no válido.")
        d = project_dir(name)
        rec = read_recipe(d)
        steps = [s for s in rec["steps"] if s.get("id") != step_id]
        new: dict[str, Any] = {"id": step_id, "module": body.module, "params": body.params}
        if body.input:
            new["parent"] = body.input
        steps.append(new)
        rec["steps"] = rechain(steps)
        write_recipe(d, rec)
        return start_run(name, RunRequest())

    @app.delete("/api/projects/{name}/steps/{step_id}")
    def delete_step(name: str, step_id: str) -> dict[str, bool]:
        d = project_dir(name)
        rec = read_recipe(d)
        rec["steps"] = rechain([s for s in rec["steps"] if s.get("id") != step_id])
        write_recipe(d, rec)
        return {"ok": True}

    # ------------------------------------------------------------------ runs
    @app.post("/api/projects/{name}/runs", status_code=202)
    def start_run(name: str, body: RunRequest) -> dict[str, str]:
        d = project_dir(name)
        job_id = uuid.uuid4().hex
        job = Job()
        jobs[job_id] = job
        args: dict[str, Any] = {"project": str(d), "allow_direct_web": True}
        if body.motivo:
            args["motivo"] = body.motivo

        def work() -> None:
            t0 = time.time()
            running.setdefault(name, {})[job_id] = t0
            try:
                out = pool.call("oa_run_recipe", args, on_event=lambda ev: job.push(_clean_event(ev)))
                job.push({"event": "finished", "run_id": Path(str(out)).name}, final=True)
            except EngineError as exc:
                job.push({"event": "failed", "error": str(exc)}, final=True)
            finally:
                running.get(name, {}).pop(job_id, None)
                timer.add_interval(d, t0, time.time())

        threading.Thread(target=work, daemon=True).start()
        return {"job": job_id}

    @app.get("/api/jobs/{job_id}/events")
    def job_events(job_id: str) -> StreamingResponse:
        job = jobs.get(job_id)
        if job is None:
            raise HTTPException(status_code=404, detail="No existe el trabajo.")

        def stream() -> Iterator[str]:
            sent = 0
            while True:
                # nunca se cede (yield) con el cerrojo tomado: si el navegador cierra, el generador se cierra limpio
                with job.cond:
                    if sent >= len(job.events) and not job.done:
                        job.cond.wait(timeout=15)
                    pending = job.events[sent:]
                    finished = job.done
                if not pending and not finished:
                    yield ": latido\n\n"
                    continue
                for ev in pending:
                    yield f"data: {json.dumps(ev, ensure_ascii=False)}\n\n"
                sent += len(pending)
                if finished and sent >= len(job.events):
                    return

        return StreamingResponse(stream(), media_type="text/event-stream")

    @app.get("/api/projects/{name}/runs")
    def list_runs(name: str) -> list[dict[str, Any]]:
        out = []
        # más reciente primero: dos runs del mismo segundo no se ordenan bien por nombre (el sufijo es una huella)
        runs = [d for d in (project_dir(name) / "runs").iterdir() if (d / "manifest.json").is_file()]
        for d in sorted(runs, key=lambda d: (d.name[:15], (d / "manifest.json").stat().st_mtime_ns), reverse=True):
            man = d / "manifest.json"
            if RUN_RE.fullmatch(d.name):
                m = json.loads(man.read_text(encoding="utf-8"))
                out.append({"run_id": d.name, "created": m.get("created"), "confirmatory": m.get("confirmatory")})
        return out

    @app.post("/api/projects/{name}/runs/{run}/pathcraft")
    def export_pathcraft(name: str, run: str, body: PathcraftRequest) -> Any:
        d = run_dir(name, run)
        if any(not re.fullmatch(r"[A-Za-z][A-Za-z0-9_]{0,63}", s) for s in body.steps):
            raise HTTPException(422, "Identificador de paso no válido.")
        args: dict[str, Any] = {
            "project": str(d.parent.parent),
            "run": run,
            "contrast": body.contrast,
            "step": body.step,
            "organ": body.organ,
            "analyze": body.analyze,
        }
        if body.steps:
            args["steps"] = body.steps
        if body.edges:
            args["edges"] = True
        res = call("oa_export_pathcraft", args)
        res["file"] = Path(res["bundle"]).name
        return res

    @app.get("/api/projects/{name}/runs/{run}/pathcraft/{file}")
    def pathcraft_file(name: str, run: str, file: str) -> FileResponse:
        if not re.fullmatch(r"[A-Za-z0-9_.-]+\.craftomics\.zip", file):
            raise HTTPException(status_code=400, detail="Nombre de fichero no válido.")
        f = run_dir(name, run) / "pathcraft" / file
        if not f.is_file():
            raise HTTPException(status_code=404, detail="No existe la exportación.")
        return FileResponse(f, media_type="application/zip", filename=file)

    @app.post("/api/projects/{name}/runs/{run}/craftbio-kb")
    def commit_craftbio_kb(name: str, run: str, body: CraftbioKbRequest) -> Any:
        d = run_dir(name, run)
        args: dict[str, Any] = {
            "project": str(d.parent.parent),
            "run": run,
            "mode": body.mode,
            "study_id": body.study_id,
            "title": body.title,
            "preset": body.preset,
            "accession": body.accession,
            "contrast": body.contrast,
            "step": body.step,
            "organ": body.organ,
            "disease": body.disease,
            "comorbidities": body.comorbidities,
            "control": body.control,
            "subregion": body.subregion,
            "dry_run": body.dry_run,
            "staging_dir": body.staging_dir,
            "capsule": body.capsule,
            "result_sha256": body.result_sha256,
            "publication_status": body.publication_status,
        }
        return call("oa_commit_craftbio_kb", args)

    @app.post("/api/projects/{name}/runs/{run}/open-pathcraft")
    def open_in_pathcraft(name: str, run: str, body: PathcraftRequest) -> dict[str, Any]:
        """Exporta `.craftomics.zip` y abre PathCraft Desktop directamente con el paquete."""
        res = export_pathcraft(name, run, body)
        exe = _find_bin("pathcraft", "OA_PATHCRAFT_BIN")
        subprocess.Popen(
            [exe, str(res["bundle"])],
            start_new_session=True,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
        )
        return {
            "launched": True,
            "bundle": res["bundle"],
            "file": res["file"],
            "has_vip": bool(res.get("has_vip")),
        }

    @app.get("/api/projects/{name}/runs/{run}/vectorcraft-pack")
    def vectorcraft_pack(name: str, run: str) -> StreamingResponse:
        """Empaqueta todos los SVG del run + manifiesto ArtCraft para abrir en VectorCraft/DeckCraft."""
        d = run_dir(name, run)
        fig_dir = d / "figures"
        svgs = (
            sorted(p for p in fig_dir.glob("*.svg") if p.is_file() and not p.is_symlink()) if fig_dir.is_dir() else []
        )
        if not svgs:
            raise HTTPException(status_code=404, detail="Este run no contiene figuras SVG todavía.")
        buf = io.BytesIO()
        index = []
        with zipfile.ZipFile(buf, "w", zipfile.ZIP_DEFLATED) as z:
            for svg in svgs:
                z.write(svg, f"svg/{svg.name}")
                step_id, _, fig_name = svg.stem.partition("__")
                index.append({"file": f"svg/{svg.name}", "step": step_id, "figure": fig_name or svg.stem})
            man_path = d / "manifest.json"
            if man_path.is_file():
                z.write(man_path, "manifest.json")
            z.writestr(
                "artcraft_pack.json",
                json.dumps(
                    {
                        "schema": "craftbio.artcraft_pack.v1",
                        "source_app": "omics-analyst",
                        "project": name,
                        "run_id": run,
                        "figures": index,
                    },
                    indent=2,
                    ensure_ascii=False,
                ),
            )
        headers = {"Content-Disposition": f'attachment; filename="{name}_{run}_vectorcraft.zip"'}
        return StreamingResponse(iter([buf.getvalue()]), media_type="application/zip", headers=headers)

    @app.get("/api/projects/{name}/compare")
    def compare_runs(name: str, a: str, b: str) -> dict[str, Any]:
        """Compara dos runs: pasos y parámetros, resultados que cambian y diferenciales comunes (T40)."""
        return build_comparison(name, a, b, run_dir(name, a), run_dir(name, b))

    @app.get("/api/projects/{name}/runs/{run}/manifest")
    def manifest(name: str, run: str) -> Any:
        return json.loads((run_dir(name, run) / "manifest.json").read_text(encoding="utf-8"))

    @app.get("/api/projects/{name}/runs/{run}/results/{file}")
    def result_rows(name: str, run: str, file: str, limit: int = 100_000) -> dict[str, Any]:
        if not RESULT_RE.fullmatch(file):
            raise HTTPException(status_code=400, detail="Nombre de resultado no válido.")
        f = run_dir(name, run) / "results" / file
        if not f.is_file():
            raise HTTPException(status_code=404, detail="No existe el resultado.")
        table = pq.read_table(f)
        cols = table.column_names
        data = table.slice(0, limit).to_pylist()
        rows = [[_json_value(r[c]) for c in cols] for r in data]
        return {"columns": cols, "rows": rows, "n": table.num_rows}

    @app.get("/api/projects/{name}/runs/{run}/results/{file}/csv")
    def result_csv(name: str, run: str, file: str) -> StreamingResponse:
        if not RESULT_RE.fullmatch(file):
            raise HTTPException(status_code=400, detail="Nombre de resultado no válido.")
        f = run_dir(name, run) / "results" / file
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
    def feature_view(name: str, run: str, feature_id: str) -> Any:
        if not re.fullmatch(r"[A-Za-z0-9_.:;|/+-]{1,200}", feature_id) or ".." in feature_id:
            raise HTTPException(status_code=400, detail="Identificador de feature no válido.")
        d = run_dir(name, run)
        return call("oa_feature_view", {"project": str(d.parent.parent), "run_id": run, "feature_id": feature_id})

    @app.post("/api/projects/{name}/runs/{run}/render")
    def render(name: str, run: str, body: RenderRequest) -> dict[str, str]:
        d = run_dir(name, run)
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

    @app.post("/api/projects/{name}/runs/{run}/report")
    def report(name: str, run: str, body: ReportRequest) -> dict[str, str]:
        if active_profile() is not None:
            raise HTTPException(status_code=404, detail="No existe.")
        d = run_dir(name, run)
        t0 = time.time()
        try:
            rel = str(call("oa_report", {"project": str(d.parent.parent), "run_id": run, "format": body.format}))
        finally:
            timer.add_interval(d.parent.parent, t0, time.time())
        return {"file": Path(rel).name}

    @app.get("/api/projects/{name}/timer")
    def project_timer(name: str) -> dict[str, Any]:
        """Tiempo humano del criterio 2: de la primera subida a abrir el informe, sin los intervalos de cálculo."""
        d = project_dir(name)
        return timer.summary(d, list(running.get(name, {}).values()))

    @app.post("/api/projects/{name}/timer/reset")
    def project_timer_reset(name: str) -> dict[str, bool]:
        timer.reset(project_dir(name))
        return {"ok": True}

    @app.post("/api/projects/{name}/runs/{run}/pptx")
    def pptx(name: str, run: str, body: PptxRequest) -> dict[str, str]:
        d = run_dir(name, run)
        args: dict[str, Any] = {"project": str(d.parent.parent), "run_id": run}
        if body.figures:
            args["figures"] = [f for f in body.figures if FIGURE_RE.fullmatch(f)]
        rel = str(call("oa_export_pptx", args))
        return {"file": Path(rel).name}

    @app.get("/api/projects/{name}/runs/{run}/files/{file}")
    def run_file(name: str, run: str, file: str) -> FileResponse:
        allowed = {
            "recipe.yaml": "",
            "commands.R": "",
            "manifest.json": "",
            "log.jsonl": "",
            "report.html": "report",
            "report.docx": "report",
            "presentation.pptx": "report",
        }
        if file not in allowed:
            raise HTTPException(status_code=400, detail="Fichero no permitido.")
        if active_profile() is not None and file in {"report.html", "report.docx"}:
            raise HTTPException(status_code=404, detail="No existe.")
        d = run_dir(name, run)
        f = d / allowed[file] / file
        if not f.is_file():
            raise HTTPException(status_code=404, detail="No existe el fichero (genéralo primero).")
        if file.startswith("report."):
            timer.mark_report(project_dir(name))  # criterio 2: el cronómetro se para al abrir el informe
        return FileResponse(f, filename=file)

    @app.get("/api/projects/{name}/runs/{run}/zip")
    def run_zip(name: str, run: str) -> StreamingResponse:
        return build_run_zip(name, run, run_dir(name, run))

    @app.get("/api/projects/{name}/runs/{run}/figures/{file}")
    def figure(name: str, run: str, file: str) -> FileResponse:
        if not FIGURE_RE.fullmatch(file):
            raise HTTPException(status_code=400, detail="Nombre de figura no válido.")
        f = run_dir(name, run) / "figures" / file
        if not f.is_file():
            raise HTTPException(status_code=404, detail="No existe la figura.")
        return FileResponse(f)

    @app.get("/api/projects/{name}/runs/{run}/artifacts/{file}")
    def run_artifact(name: str, run: str, file: str) -> FileResponse:
        if not ARTIFACT_RE.fullmatch(file):
            raise HTTPException(status_code=400, detail="Nombre de artefacto no válido.")
        f = run_dir(name, run) / "artifacts" / file
        if not f.is_file():
            raise HTTPException(status_code=404, detail="No existe el artefacto.")
        return FileResponse(f, filename=file)

    dist = web_dist()
    if dist is not None:
        app.mount("/assets", StaticFiles(directory=dist / "assets"), name="assets")

        @app.get("/{path:path}", include_in_schema=False)
        def spa(path: str) -> FileResponse:
            if path.startswith("api/"):
                raise HTTPException(status_code=404, detail="No existe.")
            f = (dist / path).resolve()
            if path and f.is_file() and f.is_relative_to(dist):
                return FileResponse(f)
            return FileResponse(dist / "index.html")

    return app


def web_dist() -> Path | None:
    """Carpeta de la web compilada (OA_WEB_DIST o web/dist del repo), si existe."""
    env = os.environ.get("OA_WEB_DIST")
    d = Path(env) if env else Path(__file__).resolve().parents[3] / "web" / "dist"
    d = d.resolve()
    return d if (d / "index.html").is_file() and (d / "assets").is_dir() else None


def _clean_event(ev: dict[str, Any]) -> dict[str, Any]:
    return {k: v for k, v in ev.items() if k not in ("v", "id")}


def _safe_cell(v: Any) -> Any:
    """Neutraliza la inyección de fórmulas en CSV (regla 23): texto que empieza por = + - @ (o tab/CR)."""
    if isinstance(v, str) and v[:1] in ("=", "+", "-", "@", "\t", "\r"):
        return "'" + v
    return v


def _json_value(v: Any) -> Any:
    if isinstance(v, float) and (math.isnan(v) or math.isinf(v)):
        return None
    return v


def read_recipe_file(d: Path) -> dict[str, Any]:
    rec = yaml.safe_load((d / "recipe.yaml").read_text(encoding="utf-8")) or {}
    rec.setdefault("seed", 20261126)
    rec["steps"] = rec.get("steps") or []
    return rec


def write_recipe_file(d: Path, rec: dict[str, Any]) -> None:
    (d / "recipe.yaml").write_text(yaml.safe_dump(rec, sort_keys=False, allow_unicode=True), encoding="utf-8")


def rechain_steps(steps: list[dict[str, Any]]) -> list[dict[str, Any]]:
    by_id = {s["id"]: s for s in steps}
    proc = [by_id[i] for i in PROCESSING_ORDER if i in by_id]
    prev: str | None = None
    for st in proc:
        st.pop("input", None)
        if prev:
            st["input"] = prev
        prev = st["id"]
    analyses = [s for s in steps if s["id"] not in PROCESSING_ORDER]
    ids = {s["id"] for s in analyses}
    for st in analyses:
        st.pop("input", None)
        parent = st.get("parent")
        if parent in ids and parent != st["id"]:
            st["input"] = parent
        elif prev:
            st["input"] = prev
    ordered: list[dict[str, Any]] = []
    placed: set[str] = set()
    pending = list(analyses)
    while pending:
        progressed = False
        for st in list(pending):
            if st.get("input") not in ids or st["input"] in placed:
                ordered.append(st)
                placed.add(st["id"])
                pending.remove(st)
                progressed = True
        if not progressed:
            for st in pending:
                st.pop("input", None)
                if prev:
                    st["input"] = prev
            ordered.extend(pending)
            break
    return proc + ordered


def build_summary(d: Path) -> dict[str, Any]:
    proj = yaml.safe_load((d / "project.yaml").read_text(encoding="utf-8")) or {}
    blocks = []
    for b, meta in (proj.get("blocks") or {}).items():
        t = pq.read_table(d / "data" / b / "assay.parquet")
        cols = [c for c in t.column_names if c != "feature_id"]
        total = t.num_rows * max(len(cols), 1)
        missing = sum(t.column(c).null_count for c in cols)
        values = [v for c in cols for v in t.column(c).to_pylist() if v is not None]
        nan = sum(1 for v in values if isinstance(v, float) and math.isnan(v))
        zeros = sum(1 for v in values if v == 0)
        blocks.append(
            {
                "name": b,
                "layer": meta.get("layer"),
                "n_features": t.num_rows,
                "n_samples": len(cols),
                "missing_pct": round(100 * (missing + nan) / total, 2) if total else 0.0,
                "zeros": zeros,
                "prior_state": (meta.get("prior_state") or {}).get("proposed"),
                "prior_confirmed": bool((meta.get("prior_state") or {}).get("confirmed")),
            }
        )
    groups: dict[str, int] = {}
    unlabeled = 0
    design_columns: dict[str, list[str]] = {}
    design = d / "data" / "design.parquet"
    if design.is_file():
        dt = pq.read_table(design)
        for c in dt.column_names:
            if c == "sample_id":
                continue
            vals = sorted({str(v) for v in dt.column(c).to_pylist() if v not in (None, "")})
            design_columns[c] = vals[:200]
        if "group" in dt.column_names:
            for g in dt.column("group").to_pylist():
                if g is None or str(g).strip() == "":
                    unlabeled += 1
                    continue
                groups[str(g)] = groups.get(str(g), 0) + 1
    tables = proj.get("tables") or []
    checks: list[dict[str, str]] = []
    orient = {t.get("orientation") for t in tables if t.get("orientation")}
    if "samples_columns" in orient:
        checks.append({"level": "info", "text": "Samples are in columns and features in rows."})
    elif orient:
        checks.append({"level": "info", "text": "Samples are in rows and features in columns."})
    bio = {g: n for g, n in groups.items() if g not in ("QC", "BLANK")}
    if bio:
        small = [g for g, n in bio.items() if n < 3]
        if small:
            checks.append({"level": "warn", "text": f"Groups with fewer than 3 replicates: {', '.join(small)}."})
        else:
            checks.append({"level": "ok", "text": f"{len(bio)} groups with at least 3 replicates each."})
    else:
        checks.append({"level": "warn", "text": "No group (class) column was found."})
    for b in blocks:
        checks.append(
            {
                "level": "ok" if b["missing_pct"] == 0 else "info",
                "text": f"{b['name']}: {b['missing_pct']} % missing values; {b['zeros']} zeros.",
            }
        )
    if unlabeled:
        checks.append(
            {"level": "info", "text": f"{unlabeled} samples without class label: only used by the ROC Tester."}
        )
    if groups.get("QC"):
        checks.append(
            {
                "level": "info",
                "text": f"{groups['QC']} QC samples: used by the QC-RSD filter and excluded from statistics.",
            }
        )
    in_dir = d / "inputs"
    in_files = sorted(p.name for p in in_dir.iterdir() if p.is_file()) if in_dir.is_dir() else []
    return {
        "checks": checks,
        "domain": proj.get("domain", "oa"),
        "organism": proj.get("organism"),
        "sensitivity": proj.get("sensitivity"),
        "data_tier": proj.get("data_tier"),
        "blocks": blocks,
        "inputs": in_files,
        "groups": groups,
        "qc": groups.get("QC", 0),
        "blank": groups.get("BLANK", 0),
        "roles_confirmed": all(t.get("confirmed") for t in tables) if tables else True,
        "clinical": sorted((proj.get("clinical") or {}).keys()),
        "design_columns": design_columns,
        "unlabeled": unlabeled,
    }


def build_comparison(name: str, a: str, b: str, a_dir: Path, b_dir: Path) -> dict[str, Any]:
    ma = json.loads((a_dir / "manifest.json").read_text(encoding="utf-8"))
    mb = json.loads((b_dir / "manifest.json").read_text(encoding="utf-8"))
    sa = {st["id"]: st for st in ma["steps"]}
    sb = {st["id"]: st for st in mb["steps"]}
    steps: list[dict[str, Any]] = []
    for sid in sorted(set(sa) | set(sb)):
        if sid not in sa or sid not in sb:
            st = sb.get(sid) or sa[sid]
            steps.append({"id": sid, "module": st["module"], "status": "added" if sid in sb else "removed"})
            continue
        pa, pb = sa[sid].get("params") or {}, sb[sid].get("params") or {}
        changed = {
            k: {"a": pa.get(k), "b": pb.get(k)}
            for k in sorted(set(pa) | set(pb))
            if k != "kb" and pa.get(k) != pb.get(k)
        }
        outs = sorted(
            o
            for o in set(sa[sid].get("outputs") or {}) & set(sb[sid].get("outputs") or {})
            if sa[sid]["outputs"][o]["sha256"] != sb[sid]["outputs"][o]["sha256"]
        )
        status = "changed" if changed or sa[sid]["module"] != sb[sid]["module"] else "same"
        steps.append(
            {"id": sid, "module": sb[sid]["module"], "status": status, "params": changed, "results_changed": outs}
        )
    de: list[dict[str, Any]] = []
    for sid in sorted(set(sa) & set(sb)):
        oa_, ob_ = (sa[sid].get("outputs") or {}).get("de"), (sb[sid].get("outputs") or {}).get("de")
        if not oa_ or not ob_:
            continue
        ta = pq.read_table(a_dir / oa_["file"]).to_pylist()
        tb = pq.read_table(b_dir / ob_["file"]).to_pylist()
        for co in sorted({r.get("contrast", "") for r in ta} & {r.get("contrast", "") for r in tb}):
            ra = {r["feature_id"]: r for r in ta if r.get("contrast", "") == co}
            rb = {r["feature_id"]: r for r in tb if r.get("contrast", "") == co}
            sig_a = {f for f, r in ra.items() if _is_sig(r.get("adj.P.Val"))}
            sig_b = {f for f, r in rb.items() if _is_sig(r.get("adj.P.Val"))}
            common = [f for f in ra if f in rb and ra[f].get("logFC") is not None and rb[f].get("logFC") is not None]
            xs = [float(ra[f]["logFC"]) for f in common]
            ys = [float(rb[f]["logFC"]) for f in common]
            de.append(
                {
                    "step": sid,
                    "contrast": co,
                    "n_sig_a": len(sig_a),
                    "n_sig_b": len(sig_b),
                    "n_sig_both": len(sig_a & sig_b),
                    "n_common": len(common),
                    "logfc_r": _pearson(xs, ys),
                }
            )
    return {"a": a, "b": b, "style": {"a": ma.get("style"), "b": mb.get("style")}, "steps": steps, "de": de}


def build_run_zip(name: str, run: str, d: Path) -> StreamingResponse:
    buf = io.BytesIO()
    with zipfile.ZipFile(buf, "w", zipfile.ZIP_DEFLATED) as z:
        for f in sorted(d.rglob("*")):
            if not f.is_file() or f.is_symlink():
                continue
            rel = f.relative_to(d)
            if f.suffix == ".parquet":
                table = pq.read_table(f)
                sbuf = io.StringIO()
                w = csv.writer(sbuf)
                w.writerow([_safe_cell(c) for c in table.column_names])
                for row in table.to_pylist():
                    w.writerow([_safe_cell(v) for v in row.values()])
                z.writestr(str(rel.with_suffix(".csv")), sbuf.getvalue())
            z.write(f, str(rel))
    headers = {"Content-Disposition": f'attachment; filename="{name}_{run}.zip"'}
    return StreamingResponse(iter([buf.getvalue()]), media_type="application/zip", headers=headers)
