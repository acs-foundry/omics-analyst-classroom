"""CLI `oa`: cada orden traduce sus argumentos y llama a una función del motor R (`r_call`)."""

from __future__ import annotations

import argparse
import os
import sys
from collections.abc import Callable
from pathlib import Path
from typing import Any

from oa import __version__
from oa.engine import EngineError, r_call, r_eval

LAYERS = [
    "proteomica",
    "metabolomica",
    "transcriptomica",
    "microbioma",
    "bioensayo",
    "clinica",
    "imagen",
    "single_cell",
]
DOMAINS = ["oa", "la", "ma"]


def _doctor(_: argparse.Namespace) -> str:
    return r_eval(
        'cat("R", paste(R.version$major, R.version$minor, sep = "."), "\\n");'
        'cat("omicsanalyst", as.character(utils::packageVersion("omicsanalyst")), "\\n")'
    )


def _init(a: argparse.Namespace) -> str:
    args: dict[str, Any] = {
        "path": str(Path(a.proyecto).resolve()),
        "organism": a.organismo,
        "domain": getattr(a, "dominio", None) or getattr(a, "domain", "oa"),
    }
    if a.sensibilidad:
        args["sensitivity"] = a.sensibilidad
    if a.data_tier:
        args["data_tier"] = a.data_tier
    if getattr(a, "sintesis", False):
        args["kind"] = "synthesis"
    path = r_call("oa_project_init", args)
    return f"Proyecto creado en {path}"


def _import(a: argparse.Namespace) -> str:
    args: dict[str, Any] = {
        "project": str(Path(a.proyecto).resolve()),
        "file": str(Path(a.fichero).resolve()),
        "layer": a.capa,
        "format": a.formato,
        "orientation": a.orientacion,
    }
    if a.bloque:
        args["block"] = a.bloque
    if a.hoja:
        args["sheet"] = a.hoja
    if a.formato == "pd":
        args["pd_columns"] = a.columnas_pd
    for opt in (
        "galaxy_provenance",
        "hgnc_table",
        "probe_map",
        "cel_control",
        "dada2_params",
        "mirbase_mature",
        "mirna_control",
    ):
        if getattr(a, opt):
            args[opt] = str(Path(getattr(a, opt)).resolve())
    if a.nivel_metaphlan:
        args["metaphlan_level"] = a.nivel_metaphlan
    res = r_call("oa_import", args)
    assert isinstance(res, dict)
    if a.roles:
        r_call("oa_confirm_roles", {"project": args["project"], "roles_file": str(Path(a.roles).resolve())})
    lines = [
        f"Bloque '{res['block']}' importado: {res['n_features']} features × {res['n_samples']} muestras.",
        f"Estado previo propuesto: {res['prior_state']} (sin confirmar; se confirma con los roles).",
    ]
    if res.get("warning"):
        lines.append(f"Aviso: {res['warning']}")
    if res.get("validation"):
        v = res["validation"]
        fecha = f"; fecha: {v['date']}" if v.get("date") else ""
        lines.append(f"Validación: {v['status']} (informe: {v['report']}{fecha}).")
    if a.roles:
        lines.append(f"Roles y estado previo confirmados con {a.roles}.")
    elif a.formato == "mixed":
        lines.append("Revisa los roles propuestos con `oa roles` y confírmalos (--confirmar o roles.yaml).")
    return "\n".join(lines)


def _roles(a: argparse.Namespace) -> str:
    project = str(Path(a.proyecto).resolve())
    if a.confirmar or a.fichero:
        args: dict[str, Any] = {"project": project}
        if a.fichero:
            args["roles_file"] = str(Path(a.fichero).resolve())
        else:
            args["confirm_all"] = True
        r_call("oa_confirm_roles", args)
    proj = r_call("oa_read_project", {"path": project})
    assert isinstance(proj, dict)
    lines: list[str] = []
    for i, table in enumerate(proj.get("tables") or [], start=1):
        estado = "confirmados" if table.get("confirmed") else "PROPUESTOS (sin confirmar)"
        lines.append(f"Tabla {i}: {table['source']} · roles {estado}")
        for role, cols in table["roles"].items():
            if role.startswith("assay:"):
                lines.append(f"  {role}: {cols['n']} columnas → bloque {cols['block']}")
            else:
                cols = cols if isinstance(cols, list) else [cols]
                lines.append(f"  {role}: {', '.join(cols)}")
    for name, block in (proj.get("blocks") or {}).items():
        st = block["prior_state"]
        estado = "confirmado" if st.get("confirmed") else "propuesto"
        lines.append(f"Bloque {name} ({block['layer']}): estado previo {st['proposed']} ({estado})")
    return "\n".join(lines) or "El proyecto no tiene tablas ni bloques."


class ValidationFailed(Exception):
    """El proyecto no es válido: el informe ya se ha impreso."""


def _validate(a: argparse.Namespace) -> str:
    rep = r_call("oa_validate", {"project": str(Path(a.proyecto).resolve())})
    assert isinstance(rep, dict)
    lines = []
    for it in rep.get("issues") or []:
        extra = {k: v for k, v in it.items() if k not in ("type", "message")}
        lines.append(f"ERROR {it['type']}: {it.get('message', '')} {extra if extra else ''}".rstrip())
    for it in rep.get("warnings") or []:
        extra = {k: v for k, v in it.items() if k not in ("type", "message")}
        lines.append(f"AVISO {it['type']}: {it.get('message', '')} {extra if extra else ''}".rstrip())
    if not rep.get("valid"):
        print("\n".join(lines))
        raise ValidationFailed
    return "\n".join(["Proyecto válido.", *lines])


def _run(a: argparse.Namespace) -> str:
    args: dict[str, Any] = {"project": str(Path(a.proyecto).resolve())}
    if a.receta:
        args["recipe"] = str(Path(a.receta).resolve())
    if a.motivo:
        args["motivo"] = a.motivo
    run_dir = r_call("oa_run_recipe", args)
    return f"Run creado en {run_dir}"


def _freeze(a: argparse.Namespace) -> str:
    sha = r_call("oa_freeze", {"project": str(Path(a.proyecto).resolve())})
    return f"Receta congelada (SHA-256 {str(sha)[:12]}…). Los runs sin cambios serán confirmatorios."


def _export(a: argparse.Namespace) -> str:
    args: dict[str, Any] = {"project": str(Path(a.proyecto).resolve()), "run": a.run, "analyze": a.analyze}
    if a.contraste:
        args["contrast"] = a.contraste
    if a.paso:
        if len(a.paso) == 1:
            args["step"] = a.paso[0]
        else:
            args["steps"] = a.paso
    if a.aristas:
        args["edges"] = True
    if a.organo:
        args["organ"] = a.organo
    res = r_call("oa_export_pathcraft", args)
    assert isinstance(res, dict)
    lines = [
        f"CraftOmics: {res['bundle']}",
        f"{res['n_features']} features ({res['n_mapped']} con símbolo humano; especie {res['species']}).",
        "pathcraft-cli inspect: aceptado.",
    ]
    layers = res.get("layers") or []  # el motor serializa la tabla fila a fila
    if isinstance(layers, list) and len(layers) > 1:
        lines.append("Capas: " + ", ".join(f"{x['layer']} ({x['n_features']})" for x in layers))
    if "n_edges" in res:
        lines.append(f"Aristas entre capas: {res['n_edges']} sobre {res['n_common_samples']} muestras comunes.")
    if res.get("analysis"):
        lines.append(f"Análisis de PathCraft en {res['analysis']}")
    return "\n".join(lines)


def _commit_kb(a: argparse.Namespace) -> str:
    import json

    args: dict[str, Any] = {
        "project": str(Path(a.proyecto).resolve()),
        "run": a.run,
        "mode": a.mode,
        "study_id": a.study_id or "",
        "title": a.title or "",
        "preset": a.preset,
        "accession": a.accession or "",
        "contrast": a.contraste or "",
        "step": a.paso or "",
        "organ": a.organo or "",
        "disease": a.disease or "",
        "comorbidities": a.comorbidities or "",
        "control": a.control or "",
        "subregion": a.subregion or "",
        "dry_run": bool(a.dry_run),
        "staging_dir": a.staging_dir or "",
        "capsule": a.capsule or "",
        "result_sha256": a.result_sha256 or "",
        "publication_status": a.publication_status or "validado_no_publicado",
    }
    res = r_call("oa_commit_craftbio_kb", args)
    return json.dumps(res, indent=2, ensure_ascii=False)


def _mcp(a: argparse.Namespace) -> str:
    from oa.mcp_server import run_stdio

    run_stdio(Path(a.raiz), domain=getattr(a, "domain", "oa"))
    return ""


def _modules(a: argparse.Namespace) -> str:
    dom = "" if getattr(a, "all_domains", False) else getattr(a, "domain", "")
    rows = r_call(
        "oa_modules",
        {
            "include_hidden": bool(a.todos),
            "domain": dom,
            "include_experimental": bool(getattr(a, "experimental", False) or a.todos),
            "include_deprecated": bool(getattr(a, "deprecated", False) or a.todos),
        },
    )
    assert isinstance(rows, list)
    return (
        "\n".join(
            f"{r['id']:<26} {r.get('runtime', 'r'):<7} {r.get('lifecycle', 'active'):<13} "
            f"{(r.get('validation') or '-'):<13} {r.get('domains', 'oa'):<8} {r['title']}"
            for r in rows
        )
        or "No hay módulos."
    )


def _module_cmd(a: argparse.Namespace) -> str:
    from oa.modules_cli import local_modules_root, scaffold_module, set_module_lifecycle, validate_module_dir

    act = a.mod_action
    if act == "new":
        dom = a.mod_domain or getattr(a, "domain", "la")
        dest = scaffold_module(
            a.id,
            domain=dom,
            runtime=a.runtime,
            title=a.title or "",
            target_dir=Path(a.dir).expanduser() if a.dir else None,
        )
        return f"Módulo creado en {dest} (lifecycle: experimental). Valídalo con `oa module validate {dest}`."
    if act == "validate":
        issues = validate_module_dir(Path(a.ruta).expanduser().resolve())
        if issues:
            raise EngineError("Errores en módulo:\n- " + "\n- ".join(issues))
        return f"Módulo válido: {a.ruta}"
    if act == "deprecate":
        target = Path(a.ruta_o_id).expanduser()
        if not target.is_dir():
            # Buscar en carpeta local de plugins
            cands = [p for p in local_modules_root().rglob("module.yaml") if p.parent.name == a.ruta_o_id]
            if not cands:
                raise EngineError(f"No encuentro la carpeta local del módulo '{a.ruta_o_id}'.")
            target = cands[0].parent
        lc = "retired" if a.retire else "deprecated"
        mf = set_module_lifecycle(target, lc, replaced_by=a.replaced_by or "")
        return f"Actualizado {mf} -> lifecycle: {lc}"
    return _modules(a)


def _launch_file_path() -> Path | None:
    runtime = os.environ.get("XDG_RUNTIME_DIR")
    return Path(runtime) / "omics-analyst" / "launch-url" if runtime else None


def _write_launch_file(url_with_token: str) -> Path | None:
    """URL con token en un fichero 0600 (directorio 0700) de $XDG_RUNTIME_DIR; solo lo lee `oa abrir`."""
    path = _launch_file_path()
    if path is None:
        return None
    path.parent.mkdir(mode=0o700, parents=True, exist_ok=True)
    path.parent.chmod(0o700)
    tmp = path.with_name(path.name + ".tmp")
    fd = os.open(tmp, os.O_WRONLY | os.O_CREAT | os.O_TRUNC, 0o600)
    with os.fdopen(fd, "w", encoding="utf-8") as fh:
        fh.write(url_with_token + "\n")
    tmp.chmod(0o600)
    tmp.replace(path)
    return path


def _abrir(a: argparse.Namespace) -> str:
    """Abre el navegador con la URL con token que dejó `oa serve` (lanzador de escritorio; sobrevive a reinicios)."""
    import time
    import webbrowser

    path = _launch_file_path()
    deadline = time.monotonic() + max(0.0, a.espera)
    while path is None or not path.is_file():
        if time.monotonic() >= deadline:
            raise FileNotFoundError("oa serve no está en marcha (no hay URL de sesión); arráncalo con `oa serve`.")
        time.sleep(0.2)
    webbrowser.open(path.read_text(encoding="utf-8").strip())
    return "Abierto en el navegador."


def _serve(a: argparse.Namespace) -> str:
    import secrets

    import uvicorn

    from oa.api import create_app, serve_config
    from oa.workers import WorkerPool

    if a.raiz == "auto":  # la carpeta omics_analyst/ usada más recientemente (se cambia desde la página de inicio)
        from oa.discovery import omics_folders

        folders = omics_folders()
        root = max(folders, key=lambda p: p.stat().st_mtime) if folders else Path.cwd()
    else:
        root = Path(a.raiz).resolve()
    pool = WorkerPool(size=a.workers, memory_limit_gb=a.memoria_gb)
    cfg = serve_config(port=a.puerto)
    # El token es efímero y nunca sale por stdout/logs (journald): ADR 0007. Solo se puede fijar desde fuera en tests.
    fixed = os.environ.get("OA_SESSION_TOKEN") if os.environ.get("OA_TEST_MODE") == "1" else None
    token = fixed or secrets.token_urlsafe(32)
    clean_url = f"http://{cfg['host']}:{cfg['port']}/"
    launch_file = _write_launch_file(f"{clean_url}?token={token}")
    print(f"Omics-analyst en {clean_url} · proyectos en {root} · Ctrl+C para parar", flush=True)
    if launch_file is not None:
        print("Para abrirlo con la sesión: oa abrir", flush=True)
    if getattr(a, "abrir", False):
        import webbrowser

        webbrowser.open(f"{clean_url}?token={token}")
    try:
        uvicorn.run(
            create_app(projects_root=root, pool=pool, session_token=token, port=cfg["port"]),
            log_level="warning",
            **cfg,
        )
    finally:
        pool.close()
        if launch_file is not None:
            launch_file.unlink(missing_ok=True)
    return "Servidor detenido."


def _classroom_serve(a: argparse.Namespace) -> str:
    import uvicorn

    from oa.classroom import classroom_config_from_env, create_classroom_app
    from oa.engine import r_call
    from oa.workers import WorkerPool

    if os.environ.get("OA_PROFILE", "").strip().lower() != "classroom":
        raise ValueError("oa classroom serve requiere OA_PROFILE=classroom.")
    prof = r_call("oa_profile_info", {})
    cfg = classroom_config_from_env(Path(a.base), profile=prof if isinstance(prof, dict) else None)
    pool = WorkerPool(size=cfg.workers, memory_limit_gb=cfg.worker_memory_gb)
    app = None
    try:
        app = create_classroom_app(config=cfg, pool=pool)
        uvicorn_kw: dict[str, Any] = {
            "host": a.host,
            "port": a.port,
            "log_level": "warning",
            "proxy_headers": bool(cfg.proxies),
        }
        if cfg.proxies:
            uvicorn_kw["forwarded_allow_ips"] = ",".join(cfg.proxies)
        uvicorn.run(app, **uvicorn_kw)
    finally:
        if app is not None:
            app.state.stop_cleanup.set()
        pool.close()
    return "Servidor Classroom detenido."


def build_parser(default_domain: str = "oa") -> argparse.ArgumentParser:
    prog = default_domain if default_domain in DOMAINS else "oa"
    parser = argparse.ArgumentParser(
        prog=prog,
        description="Familia CraftBio Analyst (oa / la / ma): análisis local determinista en R y Python.",
    )
    parser.add_argument("--version", action="version", version=f"{prog} {__version__}")
    parser.add_argument("--domain", default=default_domain, choices=DOMAINS, help="dominio activo (oa, la, ma)")
    sub = parser.add_subparsers(dest="command")

    p = sub.add_parser("doctor", help="comprueba que el motor R está disponible")
    p.set_defaults(func=_doctor)

    p = sub.add_parser("init", help="crea un proyecto")
    p.add_argument("proyecto")
    p.add_argument(
        "--organismo",
        required=True,
        choices=["humano", "raton", "cerdo", "rata", "otro", "human", "mouse", "pig", "rat", "other"],
    )
    p.add_argument("--sensibilidad", choices=["internal", "clinical"], help="por defecto, la de la cápsula del FW")
    p.add_argument(
        "--data-tier",
        choices=["public_repository_l1", "internal_preclinical", "clinical_anon_l2"],
        help="capa de privacidad CraftBio KB v3",
    )
    p.add_argument("--dominio", choices=DOMAINS, help="dominio del proyecto (oa, la, ma)")
    p.add_argument(
        "--sintesis",
        action="store_true",
        help="proyecto de síntesis (M9): sin bloques, interno; combina contrastes de otros proyectos con meta_de",
    )
    p.set_defaults(func=_init)

    p = sub.add_parser("import", help="importa un fichero como bloque del proyecto")
    p.add_argument("proyecto")
    p.add_argument("fichero")
    p.add_argument("--capa", required=True, choices=LAYERS)
    p.add_argument(
        "--formato",
        default="table",
        choices=[
            "table",
            "pd",
            "mixed",
            "metaboanalyst",
            "fragpipe",
            "maxquant",
            "diann",
            "msdial",
            "mzmine",
            "counts",
            "featurecounts",
            "salmon",
            "kallisto",
            "asv",
            "biom",
            "qza",
            "taxonomy",
            "metaphlan",
            "humann",
            "galaxy_rma",
            "dada2_16s",
            "mirdeep2",
        ],
    )
    p.add_argument("--bloque", help="nombre del bloque (por defecto, la capa)")
    p.add_argument("--orientacion", default="auto", choices=["auto", "features_rows", "samples_rows"])
    p.add_argument("--hoja", help="hoja de Excel")
    p.add_argument("--columnas-pd", default="abundance", choices=["abundance", "normalized"])
    p.add_argument("--roles", help="roles.yaml que confirma roles y estado previo al importar")
    p.add_argument(
        "--galaxy-provenance",
        dest="galaxy_provenance",
        help="JSON con la procedencia de Galaxy (servidor, flujo, salmon y GENCODE, o CDF y RMA, o MetaPhlAn y su "
        "base); obligatorio con salmon de Galaxy, galaxy_rma, mirdeep2 y metaphlan",
    )
    p.add_argument("--hgnc-table", dest="hgnc_table", help="galaxy_rma: TSV de HGNC (symbol, entrez_id)")
    p.add_argument("--probe-map", dest="probe_map", help="galaxy_rma: TSV probeset, entrez_id (si no son <entrez>_at)")
    p.add_argument(
        "--cel-control", dest="cel_control", help="galaxy_rma: tabla de control que saca el flujo affy_rma.ga"
    )
    p.add_argument(
        "--dada2-params",
        dest="dada2_params",
        help="dada2_16s: YAML con los parámetros de DADA2 (silva_train_set, primers, trim_left, …); el fichero es la "
        "tabla de runs (sample_id, fastq_1, fastq_2)",
    )
    p.add_argument(
        "--mirbase-mature",
        dest="mirbase_mature",
        help="mirdeep2: el mature.fa (o .fa.gz) de miRBase usado en Galaxy; el fichero es el .zip de la colección o "
        "una carpeta con una tabla de Quantifier por muestra",
    )
    p.add_argument(
        "--mirna-control",
        dest="mirna_control",
        help="mirdeep2: TSV con sample_id, reads_total y reads_trimmed (del informe de cutadapt); la procedencia va "
        "en --galaxy-provenance (server, workflow_version, cutadapt_version, mirdeep2_version, mirbase_version, "
        "adapter_3p)",
    )
    p.add_argument(
        "--nivel-metaphlan",
        dest="nivel_metaphlan",
        choices=["g", "s"],
        help="metaphlan: g (género, por defecto) o s (especie); la procedencia (server, workflow_version, "
        "metaphlan_version, metaphlan_db, parameters) va en --galaxy-provenance y es obligatoria",
    )
    p.set_defaults(func=_import)

    p = sub.add_parser("roles", help="muestra los roles propuestos y los confirma")
    p.add_argument("proyecto")
    p.add_argument("--confirmar", action="store_true", help="confirma tal cual lo propuesto")
    p.add_argument("--fichero", help="roles.yaml con cambios; aplica y confirma")
    p.set_defaults(func=_roles)

    p = sub.add_parser("validate", help="comprueba roles, mapa de muestras y confusión diseño-lote")
    p.add_argument("proyecto")
    p.set_defaults(func=_validate)

    p = sub.add_parser("run", help="ejecuta la receta y crea un run en runs/")
    p.add_argument("proyecto")
    p.add_argument("--receta", help="receta distinta de recipe.yaml")
    p.add_argument("--motivo", help="obligatorio si la receta congelada ha cambiado")
    p.set_defaults(func=_run)

    p = sub.add_parser("freeze", help="congela la receta (los runs sin cambios serán confirmatorios)")
    p.add_argument("proyecto")
    p.set_defaults(func=_freeze)

    p = sub.add_parser("export", help="exporta un contraste de un run a PathCraft (.craftomics.zip)")
    p.add_argument("destino", choices=["pathcraft"])
    p.add_argument("proyecto")
    p.add_argument("--run", required=True)
    p.add_argument("--contraste")
    p.add_argument(
        "--paso",
        action="append",
        help="paso del diferencial (por defecto, el primero del run); repetido, una capa por paso en un solo paquete",
    )
    p.add_argument("--aristas", action="store_true", help="con varios --paso, añade las correlaciones entre capas")
    p.add_argument("--organo", help="órgano para el contexto de tejido de PathCraft (heart, liver…)")
    p.add_argument("--analyze", action="store_true", help="ejecuta además pathcraft-cli analyze")
    p.set_defaults(func=_export)

    p = sub.add_parser("commit-kb", help="sella un contraste del run en CraftBio KB v3 (BiologicalContext v2)")
    p.add_argument("proyecto")
    p.add_argument("--run", required=True)
    p.add_argument("--mode", default="own", choices=["own", "repository"])
    p.add_argument("--study-id", default="")
    p.add_argument("--title", default="")
    p.add_argument(
        "--preset",
        default="human-plasma-ckd",
        help="preset de BiologicalContext v2: human-plasma-ckd (por defecto), human-serum-cvd, human-kidney-biopsy "
        "(biopsia renal humana: nefropatía diabética crónica, riñón UBERON:0002113, subregión renal_cortex, control "
        "paired_adjacent_normal; cambiables con --control y --subregion), mouse-kidney-btbr, mouse-kidney-c57bl6j, "
        "mouse-liver-obesity, human-pbmc-scrna",
    )
    p.add_argument("--accession", default="")
    p.add_argument("--contraste", default="")
    p.add_argument("--paso", default="")
    p.add_argument("--organo", default="")
    p.add_argument("--disease", default="")
    p.add_argument("--comorbidities", default="")
    p.add_argument(
        "--control",
        default="",
        help="brazo control sobre el preset: healthy_volunteer, disease_control_matched, nested_case_control_matched, "
        "paired_adjacent_normal, longitudinal_baseline u other",
    )
    p.add_argument("--subregion", default="", help="subregión sobre el preset (texto o UBERON, p. ej. UBERON:0001225)")
    p.add_argument(
        "--staging-dir",
        default="",
        help="directorio de staging de la cápsula (env: FW_KB_STAGING_DIR); obligatorio sin --dry-run (DEC-2201f47c)",
    )
    p.add_argument("--capsule", default="", help="cápsula de origen para procedencia B3 (env: FW_CAPSULE)")
    p.add_argument("--result-sha256", default="", help="SHA-256 de 64 hex del resultado promovido")
    p.add_argument(
        "--publication-status",
        default="validado_no_publicado",
        choices=["validado_no_publicado", "publicado"],
        help="estado de publicación B3 del registro promovido",
    )
    p.add_argument("--dry-run", action="store_true")
    p.set_defaults(func=_commit_kb)

    p = sub.add_parser("mcp", help="servidor MCP (stdio) para Claude")
    p.add_argument("--raiz", default=".", help="carpeta de proyectos")
    p.set_defaults(func=_mcp)

    p = sub.add_parser("serve", help="abre la web local (solo en este equipo, 127.0.0.1)")
    p.add_argument(
        "--raiz",
        default=".",
        help="carpeta de proyectos (por defecto, la actual; «auto» = la omics_analyst/ más reciente)",
    )
    p.add_argument("--puerto", type=int, default=8765)
    p.add_argument("--abrir", action="store_true", help="abre el navegador con la sesión al arrancar")
    p.add_argument("--workers", type=int, default=2, help="procesos R en paralelo")
    p.add_argument("--memoria-gb", type=float, default=16, help="límite de memoria por proceso R")
    p.set_defaults(func=_serve)

    p = sub.add_parser(
        "abrir", help="abre el navegador en la web local con la sesión de `oa serve` (sin mostrar el token)"
    )
    p.add_argument("--espera", type=float, default=15.0, help="segundos máximos esperando a que `oa serve` arranque")
    p.set_defaults(func=_abrir)

    pc = sub.add_parser("classroom", help="modo servidor de Omics Atelier Classroom (M16)")
    csub = pc.add_subparsers(dest="classroom_action")
    pcs = csub.add_parser("serve", help="arranca el servidor Classroom endurecido (requiere OA_PROFILE=classroom)")
    pcs.add_argument("--host", default="127.0.0.1")
    pcs.add_argument("--port", type=int, default=8766)
    pcs.add_argument("--base", required=True, help="carpeta base de sesiones anónimas")
    pcs.set_defaults(func=_classroom_serve)

    p = sub.add_parser("modules", help="lista los módulos de análisis")
    p.add_argument("--todos", action="store_true", help="incluye ocultos, experimentales y obsoletos")
    p.add_argument("--experimental", action="store_true", help="incluye módulos en estado experimental")
    p.add_argument("--deprecated", action="store_true", help="incluye módulos obsoletos")
    p.add_argument("--all-domains", action="store_true", help="lista los módulos de oa, la y ma a la vez")
    p.set_defaults(func=_modules)

    pm = sub.add_parser("module", help="crea, valida o retira módulos plug-and-play (R o Python)")
    msub = pm.add_subparsers(dest="mod_action")
    pn = msub.add_parser("new", help="crea una plantilla de módulo en $CRAFT_DATA_DIR/analyst-modules")
    pn.add_argument("id")
    pn.add_argument("--domain", dest="mod_domain", choices=DOMAINS, help="dominio destino (oa, la, ma)")
    pn.add_argument("--runtime", default="python", choices=["python", "r"])
    pn.add_argument("--title", default="")
    pn.add_argument("--dir", help="carpeta destino personalizada")
    pn.set_defaults(func=_module_cmd)
    pv = msub.add_parser("validate", help="valida el contrato module.yaml y los ficheros de un módulo")
    pv.add_argument("ruta")
    pv.set_defaults(func=_module_cmd)
    pd = msub.add_parser("deprecate", help="marca un módulo como deprecated o retired sin borrar runs pasados")
    pd.add_argument("ruta_o_id")
    pd.add_argument("--replaced-by", default="")
    pd.add_argument("--retire", action="store_true")
    pd.set_defaults(func=_module_cmd)
    pl = msub.add_parser("list", help="lista los módulos (alias de modules)")
    pl.add_argument("--todos", action="store_true")
    pl.add_argument("--experimental", action="store_true")
    pl.add_argument("--deprecated", action="store_true")
    pl.add_argument("--all-domains", action="store_true")
    pl.set_defaults(func=_module_cmd)
    return parser


def main(argv: list[str] | None = None, default_domain: str = "oa") -> int:
    parser = build_parser(default_domain=default_domain)
    args = parser.parse_args(argv)
    func: Callable[[argparse.Namespace], str] | None = getattr(args, "func", None)
    if func is None:
        parser.print_help()
        return 0
    try:
        out = func(args)
        if out:  # `oa mcp` no debe escribir nada en stdout al terminar (es el canal del protocolo)
            print(out)
    except ValidationFailed:
        return 1
    except (EngineError, ValueError, FileExistsError, FileNotFoundError) as exc:
        print(f"{parser.prog} {args.command}: {exc}", file=sys.stderr)
        return 1
    return 0


def main_la(argv: list[str] | None = None) -> int:
    return main(argv, default_domain="la")


def main_ma(argv: list[str] | None = None) -> int:
    return main(argv, default_domain="ma")
