# syntax=docker/dockerfile:1
# BrainChart: out-of-sample centile estimation, as a self-contained container.
# The app's files are CC BY-NC-ND 4.0 (LICENSE); bundled R packages keep their
# own licences, listed in /srv/brainchart/THIRD_PARTY_LICENSES.txt.
#
# Build:  docker build -t brainchart .
# Run:    docker run --rm -p 3838:3838 brainchart
#         then open http://localhost:3838
#
# By default the app lists the BrainChart models from GitHub when asked. For an
# offline image with the models inside it:
#         docker build --build-arg BUNDLE_MODELS=true -t brainchart .
# or mount a folder of models, which is listed at start-up:
#         docker run --rm -p 3838:3838 -v /path/to/models:/srv/brainchart/models:ro brainchart

# R version and CRAN snapshot are fixed by the rocker image tag
FROM rocker/r-ver:4.5.2

# Exact commits of the GitHub-only packages. Override with --build-arg to
# move to newer versions; the build fails if they do not work together.
ARG GAMLSS2_SHA=f34c74275db05bc3194ebea964f009eb87ab1f4d
ARG GAMLSS2CHARTS_SHA=8ce31665a4fe8ffcdd7fd4686ace96c626dbbf31
# gamlssTools and gamlss2charts match the pins in the sex_mod_braincharts
# scoring pipeline (scoring_new_data/oos_reference_scores.R)
ARG GAMLSSTOOLS_SHA=6a3793554a253f3cccbb86493c3f47c30c33ff82
# models: a branch, tag or commit of BGDlab/sex_mod_braincharts
ARG MODEL_REF=main
ARG BUNDLE_MODELS=false

# Compilers (gamlss2 contains Fortran) and libraries for source installs
RUN apt-get update && apt-get install -y --no-install-recommends \
      git gfortran g++ make libcurl4-openssl-dev libssl-dev libxml2-dev \
      zlib1g-dev libfontconfig1-dev libfreetype6-dev libpng-dev \
    && rm -rf /var/lib/apt/lists/*

# R packages: CRAN binaries from the image's dated snapshot, plus exact source
# archives for distributions3 0.3.0 and the pinned GitHub packages. Archives
# are downloaded without the GitHub API, so no token is needed and GitHub's
# anonymous rate limit does not apply.
COPY docker/install_packages.R /tmp/install_packages.R
RUN GAMLSS2_SHA=$GAMLSS2_SHA GAMLSS2CHARTS_SHA=$GAMLSS2CHARTS_SHA GAMLSSTOOLS_SHA=$GAMLSSTOOLS_SHA \
    Rscript /tmp/install_packages.R && rm /tmp/install_packages.R

# The app
WORKDIR /srv/brainchart
COPY . /srv/brainchart

# Optionally bundle the models (about 12 MB) for offline use
RUN if [ "$BUNDLE_MODELS" = "true" ]; then \
      git clone --quiet --filter=blob:none --no-checkout https://github.com/BGDlab/sex_mod_braincharts.git /tmp/smb && \
      git -C /tmp/smb sparse-checkout set --no-cone '/models_to_share/' && \
      git -C /tmp/smb checkout --quiet "$MODEL_REF" && \
      cp /tmp/smb/models_to_share/*.rds /srv/brainchart/models/ && rm -rf /tmp/smb; \
    fi
# List every installed package with its licence and source location
RUN GAMLSS2_SHA=$GAMLSS2_SHA GAMLSS2CHARTS_SHA=$GAMLSS2CHARTS_SHA GAMLSSTOOLS_SHA=$GAMLSSTOOLS_SHA \
    Rscript docker/third_party_licences.R

ENV BRAINCHART_MODEL_LINK=https://github.com/BGDlab/sex_mod_braincharts/tree/${MODEL_REF}/models_to_share \
    BRAINCHART_CACHE=/tmp/brainchart-cache

# Fail the build now, rather than at start-up, if the installed versions do not
# pass the app's own compatibility checks (gamlssTools API, gamlss2charts list
# method, gamlss2 offset behaviour)
RUN Rscript -e 'source("dependencies.R"); message("Dependency checks passed")'

# Run as an unprivileged user
RUN useradd --create-home --uid 1001 shiny && chown -R shiny:shiny /srv/brainchart
USER shiny

EXPOSE 3838
HEALTHCHECK --interval=30s --timeout=5s --start-period=60s \
  CMD Rscript -e 'quit(status = !isTRUE(tryCatch(nchar(readLines(url("http://127.0.0.1:3838"), warn = FALSE)[1]) >= 0, error = function(e) FALSE)))'

CMD ["Rscript", "-e", "shiny::runApp('/srv/brainchart', host = '0.0.0.0', port = 3838, launch.browser = FALSE)"]
