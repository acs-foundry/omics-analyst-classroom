"""T99 (M16-1, M16-2, M16-3): perfil `classroom` en la API local (`OA_PROFILE=classroom oa serve`)."""

from __future__ import annotations

import io
import json
from pathlib import Path

import pytest
from fastapi.testclient import TestClient

from oa.api import create_app
from oa.workers import WorkerPool

FIXTURES = Path(__file__).resolve().parents[2] / "tests" / "fixtures" / "synthetic"

EXPECTED_CLASSROOM_MODULES = {
    "edit_exclude",
    "filter_features",
    "filter_missing_by_group",
    "missing_values",
    "impute_minprob",
    "normalize",
    "norm_median_center",
    "transform_log2",
    "fold_change",
    "ttest",
    "de_limma",
    "anova",
    "pattern_hunter",
    "correlations",
    "pca",
    "plsda",
    "oplsda",
    "random_forest",
    "heatmap",
    "dendrogram",
    "kmeans",
    "roc_univariate",
    "roc_multivariate",
    "id_mapping",
    "enrich_ora",
    "enrich_msea",
    "pathway_topology",
    "subnetwork",
}


@pytest.fixture(scope="module")
def full_pool():
    with pytest.MonkeyPatch.context() as mp:
        mp.delenv("OA_PROFILE", raising=False)
        p = WorkerPool(size=1, memory_limit_gb=4)
        yield p
        p.close()


@pytest.fixture(scope="module")
def class_pool():
    with pytest.MonkeyPatch.context() as mp:
        mp.setenv("OA_PROFILE", "classroom")
        mp.delenv("CRAFT_DATA_DIR", raising=False)
        p = WorkerPool(size=1, memory_limit_gb=4)
        p.call("oa_profile_info", {})  # arranca el worker con OA_PROFILE=classroom heredado
        yield p
        p.close()


@pytest.fixture
def full_client(full_pool: WorkerPool, tmp_path: Path, monkeypatch: pytest.MonkeyPatch):
    monkeypatch.delenv("OA_PROFILE", raising=False)
    app = create_app(projects_root=tmp_path, pool=full_pool, max_upload_bytes=5_000_000)
    with TestClient(app, base_url="http://127.0.0.1", headers={"X-OA-Token": app.state.session_token}) as c:
        yield c


@pytest.fixture
def class_client(class_pool: WorkerPool, tmp_path: Path, monkeypatch: pytest.MonkeyPatch):
    monkeypatch.setenv("OA_PROFILE", "classroom")
    monkeypatch.delenv("CRAFT_DATA_DIR", raising=False)
    app = create_app(projects_root=tmp_path, pool=class_pool, max_upload_bytes=5_000_000)
    with TestClient(app, base_url="http://127.0.0.1", headers={"X-OA-Token": app.state.session_token}) as c:
        yield c


def _wait_job(client: TestClient, job_id: str) -> dict:
    with client.stream("GET", f"/api/jobs/{job_id}/events") as r:
        assert r.status_code == 200
        for line in r.iter_lines():
            if line.startswith("data: "):
                ev = json.loads(line[6:])
                if ev.get("event") in ("finished", "failed"):
                    return ev
    raise AssertionError(f"El trabajo {job_id} no emitió evento final.")


def test_profile_inactive_by_default(full_client: TestClient):
    r = full_client.get("/api/profile")
    assert r.status_code == 200
    body = r.json()
    assert body["active"] is False
    assert body["id"] is None
    assert body["title"] == "Omics Analyst"
    assert full_client.get("/api/kb").status_code == 200


def test_profile_classroom_catalog_recipes_and_exclusions(class_client: TestClient):
    r = class_client.get("/api/profile")
    assert r.status_code == 200
    prof = r.json()
    assert prof["active"] is True
    assert prof["id"] == "classroom"
    assert prof["title"] == "Omics Atelier Classroom"
    assert set(prof["modules"]) == EXPECTED_CLASSROOM_MODULES
    assert prof["formats"] == ["table", "metaboanalyst"]
    assert prof["layers"] == ["proteomica", "metabolomica"]
    assert prof["param_limits"]["plsda"]["permutations"] == {"max": 200, "default": 200}
    assert prof["kb"]["available"] is True

    mod_ids = {m["id"] for m in class_client.get("/api/modules?include_experimental=true").json()}
    assert mod_ids == EXPECTED_CLASSROOM_MODULES
    cat_ids = {m["id"] for m in class_client.get("/api/catalog?include_experimental=true").json()}
    assert cat_ids == EXPECTED_CLASSROOM_MODULES

    bad_mod = class_client.get("/api/modules/de_counts")
    assert bad_mod.status_code == 400
    assert "Módulo fuera del perfil classroom: de_counts" in bad_mod.json()["detail"]

    assert [x["id"] for x in class_client.get("/api/recipes").json()] == ["metabolomica_grupos"]
    assert class_client.get("/api/recipes/transcriptomica_conteos").status_code == 400
    assert class_client.get("/api/kb").status_code == 404


def test_profile_classroom_guards_projects_uploads_steps_and_report(class_client: TestClient):
    assert (
        class_client.post("/api/projects", json={"name": "bad", "organism": "human", "domain": "la"}).status_code == 400
    )
    r_clin = class_client.post(
        "/api/projects", json={"name": "claseclin", "organism": "human", "sensitivity": "clinical", "domain": "oa"}
    )
    assert r_clin.status_code == 400
    assert "clínicos" in r_clin.json()["detail"].lower()
    r_tier = class_client.post(
        "/api/projects",
        json={"name": "clasetier", "organism": "human", "data_tier": "clinical_anon_l2", "domain": "oa"},
    )
    assert r_tier.status_code == 400
    r = class_client.post(
        "/api/projects", json={"name": "clase", "organism": "human", "sensitivity": "internal", "domain": "oa"}
    )
    assert r.status_code == 201
    proj = class_client.get("/api/projects/clase").json()
    assert proj["sensitivity"] == "internal"
    assert proj["domain"] == "oa"

    with (FIXTURES / "counts_rnaseq.csv").open("rb") as fh:
        bad_up = class_client.post(
            "/api/projects/clase/files",
            files={"file": ("counts.csv", fh, "text/csv")},
            data={"layer": "transcriptomica", "format": "counts"},
        )
    assert bad_up.status_code == 400
    assert "perfil classroom" in bad_up.json()["detail"]

    bad_paste = class_client.post(
        "/api/projects/clase/paste",
        json={"text": "a\tb\n1\t2", "layer": "metabolomica", "format": "table", "raw_only": True},
    )
    assert bad_paste.status_code == 400

    assert class_client.post("/api/projects/clase/demo", json={"demo_id": "rnaseq_counts"}).status_code == 400
    assert class_client.post("/api/projects/clase/demo", json={"demo_id": "metabolomics_qc"}).status_code == 201

    bad_step = class_client.put(
        "/api/projects/clase/steps/bad", json={"module": "de_counts", "params": {"block": "metabolomica"}}
    )
    assert bad_step.status_code == 202
    ev = _wait_job(class_client, bad_step.json()["job"])
    assert ev["event"] == "failed"
    assert "Módulo fuera del perfil classroom: de_counts" in ev["error"]
    assert class_client.get("/api/projects/clase/runs").json() == []

    # quitar el paso malo y probar tope de permutaciones en plsda
    assert class_client.delete("/api/projects/clase/steps/bad").status_code == 200
    over_lim = class_client.put(
        "/api/projects/clase/steps/plsda",
        json={"module": "plsda", "params": {"block": "metabolomica", "permutations": 500}},
    )
    assert over_lim.status_code == 202
    ev2 = _wait_job(class_client, over_lim.json()["job"])
    assert ev2["event"] == "failed"
    assert "perfil classroom" in ev2["error"]
    assert class_client.get("/api/projects/clase/runs").json() == []

    # correr pca válido y comprobar que /report devuelve 404 bajo perfil
    assert class_client.delete("/api/projects/clase/steps/plsda").status_code == 200
    ok_pca = class_client.put(
        "/api/projects/clase/steps/pca",
        json={"module": "pca", "params": {"block": "metabolomica", "run_permanova": False}},
    )
    assert ok_pca.status_code == 202
    ev3 = _wait_job(class_client, ok_pca.json()["job"])
    assert ev3["event"] == "finished"
    run_id = ev3["run_id"]
    rep = class_client.post(f"/api/projects/clase/runs/{run_id}/report", json={"format": "html"})
    assert rep.status_code == 404


def test_c4_log2_chain_with_mfilter_and_c5_extensions(class_client: TestClient, tmp_path: Path):
    # C5: con perfil classroom un .zip debe rechazarse con 415
    assert (
        class_client.post(
            "/api/projects", json={"name": "log2p", "organism": "human", "sensitivity": "internal"}
        ).status_code
        == 201
    )
    zip_up = class_client.post(
        "/api/projects/log2p/files",
        files={"file": ("datos.zip", io.BytesIO(b"PK\x03\x04"), "application/zip")},
        data={"layer": "metabolomica", "format": "table"},
    )
    assert zip_up.status_code == 415

    # C4: bloque sintetico en escala log2 -> filter + mfilter + missing (impute_minprob) en ese orden
    csv_log2 = (
        "Sample,Group,F1,F2,F3,F4,F5,F6\n"
        "S1,A,10.2,11.1,12.0,13.4,,14.1\n"
        "S2,A,10.5,11.3,12.2,13.1,10.9,14.3\n"
        "S3,A,10.1,,12.4,13.3,10.7,14.2\n"
        "S4,B,11.2,12.1,13.0,14.4,11.5,15.1\n"
        "S5,B,11.5,12.3,,14.1,11.9,15.3\n"
        "S6,B,11.1,12.0,13.4,14.3,11.7,\n"
    )
    up = class_client.post(
        "/api/projects/log2p/files",
        files={"file": ("log2.csv", io.BytesIO(csv_log2.encode("utf-8")), "text/csv")},
        data={"layer": "metabolomica", "format": "metaboanalyst", "orientation": "samples_rows"},
    )
    assert up.status_code == 201
    assert class_client.post("/api/projects/log2p/roles/confirm", json={"confirm_all": True}).status_code == 200
    assert class_client.get("/api/projects/log2p/summary").json()["blocks"][0]["prior_state"] == "log"

    j1 = class_client.put(
        "/api/projects/log2p/steps/filter",
        json={"module": "filter_features", "params": {"block": "metabolomica", "filter_by": "iqr", "filter_pct": 0}},
    )
    assert j1.status_code == 202
    assert _wait_job(class_client, j1.json()["job"])["event"] == "finished"

    j2 = class_client.put(
        "/api/projects/log2p/steps/mfilter",
        json={"module": "filter_missing_by_group", "params": {"block": "metabolomica", "min_fraction": 0.5}},
    )
    assert j2.status_code == 202
    assert _wait_job(class_client, j2.json()["job"])["event"] == "finished"

    j3 = class_client.put(
        "/api/projects/log2p/steps/missing",
        json={"module": "impute_minprob", "params": {"block": "metabolomica"}},
    )
    assert j3.status_code == 202
    assert _wait_job(class_client, j3.json()["job"])["event"] == "finished"

    steps = class_client.get("/api/projects/log2p/recipe").json()["steps"]
    assert [s["id"] for s in steps] == ["filter", "mfilter", "missing"]
    assert steps[1]["input"] == "filter"
    assert steps[2]["input"] == "mfilter"

    assert class_client.delete("/api/projects/log2p/steps/mfilter").status_code == 200
    steps_after = class_client.get("/api/projects/log2p/recipe").json()["steps"]
    assert [s["id"] for s in steps_after] == ["filter", "missing"]
    assert steps_after[1]["input"] == "filter"


def test_c5_empty_allowed_extensions_rejects_csv(tmp_path: Path, monkeypatch: pytest.MonkeyPatch):
    class EmptyExtPool:
        def call(self, fn: str, args: dict):
            if fn == "oa_profile_info":
                return {
                    "active": True,
                    "id": "empty",
                    "title": "Empty",
                    "limits": {"allowed_extensions": []},
                    "layers": ["metabolomica"],
                    "formats": ["table"],
                }
            if fn == "oa_project_init":
                d = Path(args["path"])
                d.mkdir(parents=True, exist_ok=True)
                (d / "project.yaml").write_text(
                    "organism: human\nsensitivity: internal\ndomain: oa\n", encoding="utf-8"
                )
                return str(d)
            raise AssertionError(f"No debería llamar a {fn}")

    monkeypatch.setenv("OA_PROFILE", "empty")
    app = create_app(projects_root=tmp_path, pool=EmptyExtPool(), max_upload_bytes=5_000_000)  # type: ignore[arg-type]
    with TestClient(app, base_url="http://127.0.0.1", headers={"X-OA-Token": app.state.session_token}) as c:
        assert c.post("/api/projects", json={"name": "p1", "organism": "human"}).status_code == 201
        r = c.post(
            "/api/projects/p1/files",
            files={"file": ("a.csv", io.BytesIO(b"a,b\n1,2\n"), "text/csv")},
            data={"layer": "metabolomica", "format": "table"},
        )
        assert r.status_code == 415
