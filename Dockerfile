FROM rocker/shiny:4.4.2

LABEL org.opencontainers.image.title="OmicsAnalyst Classroom"
LABEL org.opencontainers.image.description="Open-source Dockerized R/Shiny teaching platform for proteomics & metabolomics analysis"
LABEL org.opencontainers.image.licenses="MIT"

ENV DEBIAN_FRONTEND=noninteractive
ENV R_REMOTES_NO_ERRORS_FROM_WARNINGS=true

RUN apt-get update && apt-get install -y --no-install-recommends \
    build-essential \
    curl \
    gfortran \
    libcurl4-openssl-dev \
    libfontconfig1-dev \
    libfreetype6-dev \
    libfribidi-dev \
    libharfbuzz-dev \
    libjpeg-dev \
    libpng-dev \
    libssl-dev \
    libtiff5-dev \
    libxml2-dev \
    zlib1g-dev \
    && rm -rf /var/lib/apt/lists/*

COPY docker/install_packages.R /tmp/install_packages.R
RUN Rscript /tmp/install_packages.R && rm -f /tmp/install_packages.R

RUN rm -rf /srv/shiny-server/*

WORKDIR /srv/shiny-server
COPY app.R /srv/shiny-server/app.R
COPY R /srv/shiny-server/R
COPY www /srv/shiny-server/www
COPY data /srv/shiny-server/data
COPY tests /srv/shiny-server/tests

# Run unit tests at image build time to guarantee statistical integrity inside Docker
RUN Rscript /srv/shiny-server/tests/run_tests.R

RUN chown -R shiny:shiny /srv/shiny-server

USER shiny

EXPOSE 3838

HEALTHCHECK --interval=30s --timeout=5s --start-period=20s --retries=3 \
  CMD curl -fsS http://127.0.0.1:3838/ >/dev/null || exit 1

CMD ["Rscript", "-e", "shiny::runApp('/srv/shiny-server', host='0.0.0.0', port=3838)"]
