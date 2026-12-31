# Omics Atelier Classroom (v2)

Public MIT classroom edition of the tabular omics analysis platform.
Contains only the 28 modules declared in `engine/inst/profiles/classroom.yaml`,
the deterministic `classroom_kb.sqlite` built from public pathway data, and the
3 teaching example datasets.

## Local checks

```bash
make check
```

## Serve (classroom mode)

```bash
OA_PROFILE=classroom oa classroom serve --host 0.0.0.0 --port 8765 --base /tmp/oac_sessions
```

## License

MIT — see `LICENSE`.
