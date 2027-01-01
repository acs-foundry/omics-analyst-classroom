# Omics Atelier Classroom (v2) - hardened non-root container image (M16-13)
FROM node:22-alpine AS web-build
WORKDIR /web
COPY web/package.json web/package-lock.json ./
RUN npm ci
COPY web/index.html web/tsconfig.json web/vite.config.ts ./
COPY web/src ./src
COPY web/public ./public
RUN npm run build

FROM rocker/r-ver:4.4.2

ENV DEBIAN_FRONTEND=noninteractive \
    PYTHONUNBUFFERED=1 \
    PYTHONDONTWRITEBYTECODE=1 \
    OA_PROFILE=classroom \
    OA_CLASSROOM_KB=/app/engine/inst/classroom/classroom_kb.sqlite \
    R_LIBS_SITE=/usr/local/lib/R/site-library \
    HOME=/tmp

RUN apt-get update && apt-get install -y --no-install-recommends \
        python3 python3-venv python3-pip \
        libcurl4-openssl-dev libssl-dev libxml2-dev \
        libfontconfig1-dev libfreetype6-dev libpng-dev libtiff5-dev libjpeg-dev \
        libharfbuzz-dev libfribidi-dev libsqlite3-dev libv8-dev \
        zlib1g-dev libbz2-dev liblzma-dev ca-certificates curl \
    && rm -rf /var/lib/apt/lists/*

# Install CRAN + Bioconductor packages required by the 28 Classroom modules
RUN Rscript -e 'install.packages(c( \
        "BiocManager", "DBI", "RSQLite", "digest", "e1071", "ggplot2", \
        "ggrepel", "igraph", "jsonlite", "jsonvalidate", "nanoparquet", \
        "pROC", "patchwork", "ragg", "randomForest", "readxl", "svglite", "yaml", \
        "circlize", "officer" \
    ), repos = "https://cloud.r-project.org", Ncpus = 4)' \
 && Rscript -e 'BiocManager::install(c( \
        "S4Vectors", "SummarizedExperiment", "MultiAssayExperiment", \
        "ComplexHeatmap", "impute", "imputeLCMD", "limma", "pcaMethods", \
        "preprocessCore", "ropls" \
    ), ask = FALSE, update = FALSE)'

# Create unprivileged runtime user (UID/GID 1000)
RUN groupadd --gid 1000 oac \
 && useradd --uid 1000 --gid 1000 --create-home --shell /usr/sbin/nologin oac \
 && mkdir -p /app /data/sessions /app/.rlib \
 && chown -R oac:oac /data/sessions

WORKDIR /app

COPY --chown=oac:oac engine ./engine
COPY --chown=oac:oac oa ./oa
COPY --from=web-build --chown=oac:oac /web/dist ./web/dist
COPY --chown=oac:oac LICENSE README.md ./

RUN R CMD INSTALL --no-test-load --library=/app/.rlib engine \
 && python3 -m venv /opt/venv \
 && /opt/venv/bin/pip install --no-cache-dir --upgrade pip \
 && /opt/venv/bin/pip install --no-cache-dir ./oa \
 && chown -R oac:oac /app

ENV PATH="/opt/venv/bin:${PATH}" \
    R_LIBS="/app/.rlib:/usr/local/lib/R/site-library"

USER 1000:1000
EXPOSE 8765

HEALTHCHECK --interval=30s --timeout=5s --start-period=15s --retries=3 \
    CMD curl -sf http://127.0.0.1:8765/api/profile >/dev/null || exit 1

CMD ["oa", "classroom", "serve", "--host", "0.0.0.0", "--port", "8765", "--base", "/data/sessions"]
