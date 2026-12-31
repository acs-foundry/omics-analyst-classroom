#!/usr/bin/env python3
"""Build deterministic `classroom_kb.sqlite` from Classroom v1.1.0 `pathway_kb.json` (MIT, M16-10).

Built strictly from public Classroom pathway_kb.json data.
Produces byte-identical SHA-256 on repeated runs (sorted inserts, fixed schema, VACUUM).
"""

from __future__ import annotations

import argparse
import hashlib
import json
import sqlite3
from pathlib import Path

SCHEMA_SQL = """
CREATE TABLE entities (
    symbol TEXT PRIMARY KEY,
    entity_kind TEXT NOT NULL,
    uniprot_id TEXT,
    hmdb_id TEXT,
    kegg_id TEXT,
    chebi_id TEXT,
    lipidmaps_id TEXT
);
CREATE TABLE entity_aliases (
    alias TEXT NOT NULL,
    symbol TEXT NOT NULL
);
CREATE TABLE orthologs (
    species TEXT NOT NULL,
    source_id TEXT NOT NULL,
    human_symbol TEXT NOT NULL
);
CREATE TABLE pathways (
    pathway_id TEXT PRIMARY KEY,
    name TEXT NOT NULL,
    source_db TEXT NOT NULL
);
CREATE TABLE pathway_members (
    pathway_id TEXT NOT NULL,
    symbol TEXT NOT NULL,
    PRIMARY KEY (pathway_id, symbol)
);
CREATE TABLE edges (
    source TEXT NOT NULL,
    target TEXT NOT NULL,
    sign TEXT,
    source_db TEXT NOT NULL,
    confidence REAL NOT NULL
);
CREATE INDEX idx_entity_aliases_alias ON entity_aliases(alias);
CREATE INDEX idx_pathways_source_db ON pathways(source_db);
CREATE INDEX idx_edges_source_db ON edges(source_db);
"""


def _norm_key(raw: str) -> str:
    return raw.strip().lower().replace("-", "_").replace(" ", "_")


def build_classroom_kb(src_json: Path, out_sqlite: Path) -> str:
    kb = json.loads(src_json.read_text(encoding="utf-8"))
    out_sqlite.parent.mkdir(parents=True, exist_ok=True)
    if out_sqlite.exists():
        out_sqlite.unlink()

    entities: dict[str, str] = {}
    pathways: list[tuple[str, str, str]] = []
    members: set[tuple[str, str]] = set()
    edges: set[tuple[str, str, str, str, float]] = set()
    norm_to_symbol: dict[str, str] = {}

    for pw in sorted(kb.get("pathways") or [], key=lambda p: str(p["id"])):
        pid = str(pw["id"])
        pname = str(pw["name"])
        domain = str(pw.get("domain", "metabolomics")).lower()
        source_db = "Classroom-Metabolomics" if domain == "metabolomics" else "Classroom-Proteomics"
        kind = "metabolite" if domain == "metabolomics" else "protein"
        pathways.append((pid, pname, source_db))
        for raw_m in pw.get("members") or []:
            sym = str(raw_m).strip().upper()
            if not sym:
                continue
            entities.setdefault(sym, kind)
            norm_to_symbol.setdefault(_norm_key(str(raw_m)), sym)
            members.add((pid, sym))
        for edge in pw.get("edges") or []:
            if not isinstance(edge, list) or len(edge) < 2:
                continue
            src = str(edge[0]).strip().upper()
            dst = str(edge[1]).strip().upper()
            if not src or not dst:
                continue
            entities.setdefault(src, kind)
            entities.setdefault(dst, kind)
            norm_to_symbol.setdefault(_norm_key(str(edge[0])), src)
            norm_to_symbol.setdefault(_norm_key(str(edge[1])), dst)
            edges.add((src, dst, "undirected", "Classroom-MIT", 0.8))

    aliases: set[tuple[str, str]] = set()
    for sym in entities:
        aliases.add((sym.lower(), sym))
        aliases.add((_norm_key(sym), sym))
    for raw_alias, raw_target in sorted((kb.get("synonyms") or {}).items()):
        target_sym = norm_to_symbol.get(_norm_key(str(raw_target)))
        if target_sym:
            aliases.add((str(raw_alias).strip().lower(), target_sym))
            aliases.add((_norm_key(str(raw_alias)), target_sym))

    con = sqlite3.connect(str(out_sqlite))
    try:
        con.executescript(SCHEMA_SQL)
        con.executemany(
            "INSERT INTO entities(symbol, entity_kind, uniprot_id, hmdb_id, kegg_id, chebi_id, lipidmaps_id) "
            "VALUES (?, ?, NULL, NULL, NULL, NULL, NULL)",
            [(sym, entities[sym]) for sym in sorted(entities)],
        )
        con.executemany(
            "INSERT INTO entity_aliases(alias, symbol) VALUES (?, ?)",
            sorted(aliases),
        )
        con.executemany(
            "INSERT INTO pathways(pathway_id, name, source_db) VALUES (?, ?, ?)",
            sorted(pathways),
        )
        con.executemany(
            "INSERT INTO pathway_members(pathway_id, symbol) VALUES (?, ?)",
            sorted(members),
        )
        con.executemany(
            "INSERT INTO edges(source, target, sign, source_db, confidence) VALUES (?, ?, ?, ?, ?)",
            sorted(edges),
        )
        con.commit()
        con.execute("VACUUM")
    finally:
        con.close()

    return hashlib.sha256(out_sqlite.read_bytes()).hexdigest()


def main() -> int:
    ap = argparse.ArgumentParser(description="Build deterministic classroom_kb.sqlite from pathway_kb.json (MIT).")
    ap.add_argument(
        "--src",
        type=Path,
        default=Path("data/pathway_kb.json"),
    )
    ap.add_argument(
        "--out",
        type=Path,
        default=Path(__file__).resolve().parents[1] / "engine" / "inst" / "classroom" / "classroom_kb.sqlite",
    )
    a = ap.parse_args()
    sha = build_classroom_kb(a.src, a.out)
    print(f"classroom_kb.sqlite built: {a.out} sha256={sha}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
