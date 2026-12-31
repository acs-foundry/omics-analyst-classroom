# Omics Atelier Classroom (v2) - public MIT check suite
FW_R_LIB ?= $(HOME)/Projects/research/.local/runtimes/fw-r/4.6/library
RLIB     := $(CURDIR)/.rlib
export R_LIBS := $(RLIB):$(FW_R_LIB)
export PYTHONPATH := $(CURDIR)/oa/src
PY       := .venv/bin/python

.PHONY: check ascii-r lint-py test-py install-r lint-r test-r web
check: lint-py test-py ascii-r lint-r test-r

ascii-r:
	python3 scripts/r_ascii.py

install-r:
	mkdir -p $(RLIB)
	R CMD INSTALL --no-test-load --library=$(RLIB) engine >/dev/null

lint-r: install-r
	Rscript -e 'l <- lintr::lint_package("engine"); print(l); quit(status = length(l) > 0)'

test-r: install-r
	Rscript -e 'res <- testthat::test_dir("engine/tests/testthat", package = "omicsanalyst", load_package = "installed", reporter = "summary", stop_on_failure = TRUE)'

lint-py:
	$(PY) -m ruff check oa && $(PY) -m ruff format --check oa

test-py: install-r
	$(PY) -m pytest -q oa/tests

web:
	cd web && npm run build
