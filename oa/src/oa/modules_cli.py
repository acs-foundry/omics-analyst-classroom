"""CLI de gestión de módulos plug-and-play para la familia Analyst (oa / la / ma).

Permite crear plantillas de módulos R o Python en `$CRAFT_DATA_DIR/analyst-modules/<domain>/<id>`,
validarlos contra el contrato `module.yaml` v2 y marcar módulos obsoletos (`deprecated`/`retired`)
sin romper la reproducibilidad de runs históricos.
"""

from __future__ import annotations

import os
import re
from pathlib import Path
from typing import Any

import yaml

ID_RE = re.compile(r"^[a-z][a-z0-9_]{1,48}$")
DOMAINS = {"oa", "la", "ma"}
RUNTIMES = {"r", "python"}
LIFECYCLES = {"active", "experimental", "deprecated", "retired"}
VALIDATIONS = {"experimental", "validated"}
DEFAULT_LAYERS = {"oa": "proteomica", "la": "bioensayo", "ma": "clinica"}


def local_modules_root() -> Path:
    craft = os.environ.get("CRAFT_DATA_DIR")
    if craft:
        return Path(craft).expanduser() / "analyst-modules"
    return Path.home() / "Datos" / "CraftBio" / "analyst-modules"


def scaffold_module(
    module_id: str,
    domain: str = "la",
    runtime: str = "python",
    title: str = "",
    target_dir: Path | None = None,
) -> Path:
    if not ID_RE.fullmatch(module_id):
        raise ValueError("Identificador de módulo no válido: minúsculas, números y _, empezando por letra.")
    if domain not in DOMAINS:
        raise ValueError(f"Dominio no válido: {domain} (usa oa, la o ma).")
    if runtime not in RUNTIMES:
        raise ValueError(f"Runtime no válido: {runtime} (usa python o r).")

    dest = (target_dir / module_id) if target_dir else (local_modules_root() / domain / module_id)
    if dest.exists():
        raise FileExistsError(f"Ya existe la carpeta del módulo: {dest}")
    dest.mkdir(parents=True, exist_ok=False)

    layer = DEFAULT_LAYERS[domain]
    yaml_doc: dict[str, Any] = {
        "id": module_id,
        "version": "0.1.0",
        "title": title or module_id.replace("_", " ").title(),
        "domain": [domain],
        "runtime": runtime,
        "lifecycle": "experimental",
        "validation": {"status": "experimental"},
        "layers": [layer],
        "packages": ["numpy", "pandas", "matplotlib"] if runtime == "python" else ["stats", "ggplot2"],
        "ui": {
            "section": "Experimental / Custom",
            "view": "static",
            "result": "summary",
            "figure": "main_plot",
            "omit_block": domain in {"la", "ma"},
            "no_feature_view": domain in {"la", "ma"},
            "table_columns": ["metric", "value"],
            "sort_by": "metric",
        },
        "params": {
            "type": "object",
            "additionalProperties": False,
            "properties": {
                "alpha": {"type": "number", "minimum": 0.001, "maximum": 0.5, "default": 0.05},
            },
        },
        "outputs": [{"name": "summary", "type": "table", "columns": ["metric", "value"]}],
        "citations": [],
    }
    (dest / "module.yaml").write_text(yaml.safe_dump(yaml_doc, sort_keys=False, allow_unicode=True), encoding="utf-8")

    if runtime == "python":
        (dest / "run.py").write_text(
            '"""Módulo personalizado generado con `analyst module new`."""\n\n'
            "import pandas as pd\n\n\n"
            "def run(ds, params, ctx):\n"
            '    alpha = float(params.get("alpha", 0.05))\n'
            '    df = pd.DataFrame([{"metric": "alpha", "value": alpha}, {"metric": "seed", "value": ctx.seed}])\n'
            '    return {"results": {"summary": df}}\n',
            encoding="utf-8",
        )
        (dest / "plot.py").write_text(
            "import matplotlib.pyplot as plt\n\n\n"
            "def plot(results, params, style):\n"
            '    df = results["summary"]\n'
            "    fig, ax = plt.subplots()\n"
            '    ax.bar(df["metric"].astype(str), df["value"].astype(float))\n'
            f'    ax.set_title("{module_id}")\n'
            '    return {"main_plot": {"figure": fig, "height_ratio": 0.7, "spec": {"type": "bar"}}}\n',
            encoding="utf-8",
        )
    else:
        (dest / "run.R").write_text(
            "run <- function(ds, params, ctx) {\n"
            "  alpha <- as.numeric(params$alpha %||% 0.05)\n"
            '  df <- data.frame(metric = c("alpha", "seed"), value = c(alpha, ctx$seed), stringsAsFactors = FALSE)\n'
            "  list(ds = ds, results = list(summary = df))\n"
            "}\n",
            encoding="utf-8",
        )
        (dest / "plot.R").write_text(
            "plot <- function(results, params, style) {\n"
            "  d <- results$summary\n"
            "  p <- ggplot2::ggplot(d, ggplot2::aes(x = .data$metric, y = .data$value)) +\n"
            "    ggplot2::geom_col() + style$theme\n"
            '  list(main_plot = list(plot = p, spec = list(type = "bar", data = "results/summary.parquet")))\n'
            "}\n",
            encoding="utf-8",
        )
    return dest


def validate_module_dir(mod_dir: Path) -> list[str]:
    issues: list[str] = []
    mf = mod_dir / "module.yaml"
    if not mf.is_file():
        return [f"Falta module.yaml en {mod_dir}"]
    y = yaml.safe_load(mf.read_text(encoding="utf-8")) or {}
    mid = str(y.get("id", ""))
    if not ID_RE.fullmatch(mid):
        issues.append(f"id no válido: '{mid}'")
    if mid and mid != mod_dir.name:
        issues.append(f"id '{mid}' no coincide con el nombre de carpeta '{mod_dir.name}'")
    for req in ("version", "title", "params", "outputs"):
        if req not in y:
            issues.append(f"Falta campo obligatorio '{req}' en module.yaml")
    rt = str(y.get("runtime", "r")).lower()
    if rt not in RUNTIMES:
        issues.append(f"runtime no válido: '{rt}'")
    elif rt == "python" and not (mod_dir / "run.py").is_file():
        issues.append("runtime: python requiere run.py")
    elif rt == "r" and not (mod_dir / "run.R").is_file():
        issues.append("runtime: r requiere run.R")
    lc = str(y.get("lifecycle", "active")).lower()
    if lc not in LIFECYCLES:
        issues.append(f"lifecycle no válido: '{lc}'")
    val = y.get("validation")
    if val is not None:
        if not isinstance(val, dict):
            issues.append("validation debe ser un mapeo con 'status' (experimental|validated)")
        else:
            raw_status = val.get("status")
            if not isinstance(raw_status, str) or raw_status.strip().lower() not in VALIDATIONS:
                issues.append(f"validation.status no válido: '{raw_status}' (usa experimental o validated)")
    doms = y.get("domain", ["oa"])
    if isinstance(doms, str):
        doms = [doms]
    bad_d = [d for d in doms if str(d).lower() not in DOMAINS]
    if bad_d:
        issues.append(f"domain no válido: {bad_d}")
    return issues


def set_module_lifecycle(mod_dir: Path, lifecycle: str, replaced_by: str = "") -> Path:
    if lifecycle not in LIFECYCLES:
        raise ValueError(f"Lifecycle no válido: {lifecycle}")
    mf = mod_dir / "module.yaml"
    if not mf.is_file():
        raise FileNotFoundError(f"No existe {mf}")
    y = yaml.safe_load(mf.read_text(encoding="utf-8")) or {}
    y["lifecycle"] = lifecycle
    if replaced_by:
        y["replaced_by"] = replaced_by
    mf.write_text(yaml.safe_dump(y, sort_keys=False, allow_unicode=True), encoding="utf-8")
    return mf
