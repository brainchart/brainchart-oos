# Building and running the container image

Ready-built images are published as `ghcr.io/brainchart/brainchart-oos` (see the main README). This page covers building the image yourself and the build options.

## Build and run

From the repository folder:

```
docker build -t brainchart-oos .
docker run --rm -p 3838:3838 brainchart-oos
```

then open http://localhost:3838. Alternatively, `docker compose up --build` builds and starts it using `docker-compose.yml`.

The image is based on `rocker/r-ver:4.5.2`, which fixes R and the CRAN snapshot. The first build installs the R packages and compiles gamlss2 (Fortran), which takes several minutes; on Apple Silicon packages without prebuilt arm64 binaries are compiled from source, which takes longer. Later builds reuse the cached layers unless the pinned versions change. The build ends by running the app's dependency checks ("Dependency checks passed"), so an incompatible combination of package versions fails at build time rather than when scoring.

To see the full log of a failing build:

```
docker build --progress=plain -t brainchart-oos . 2>&1 | tee build.log
```

## Build options

| Build argument | Default | Effect |
|---|---|---|
| `BUNDLE_MODELS` | `false` | `true` copies the BrainChart models into the image for offline use |
| `MODEL_REF` | `main` | branch, tag or commit of `BGDlab/sex_mod_braincharts` for bundled models and the default model link |
| `GAMLSS2_SHA` | `f34c742…` | gamlss2 commit |
| `GAMLSS2CHARTS_SHA` | `8ce3166…` | gamlss2charts commit (`megardn/gamlss2charts`) |
| `GAMLSSTOOLS_SHA` | `6a37935…` | gamlssTools commit |

For example, an offline image with the models at a fixed commit:

```
docker build --build-arg BUNDLE_MODELS=true --build-arg MODEL_REF=<commit> -t brainchart-oos-offline .
```

Check the models' licence before sharing an image that contains them.

Packages are downloaded as plain source archives rather than through the GitHub API, so no GitHub token is needed and GitHub's anonymous rate limit does not apply. distributions3 is installed at 0.3.0, as the pinned gamlss2 requires, because the image's CRAN snapshot (March 2026) predates it.

## Building for another architecture

An image built on Apple Silicon is arm64 and runs natively only on ARM machines. To build an amd64 image (for most Linux servers and Windows PCs) on a Mac:

```
docker buildx build --platform linux/amd64 -t brainchart-oos:amd64 --load .
```

The published images on ghcr.io already contain both architectures.

## Running

| Option | Effect |
|---|---|
| `-p 8080:3838` | serve on port 8080 instead of 3838 |
| `-v /path/to/models:/srv/brainchart/models:ro` | make a local folder of models available (listed at start-up) |
| `-e BRAINCHART_MODEL_LINK=<GitHub link>` | change the default model source |
| `-d --restart unless-stopped --name brainchart` | run in the background; stop with `docker stop brainchart` |

The container runs the app as an unprivileged user and keeps no data: uploaded files exist only for the session. The licences of all software in the image are listed in `/srv/brainchart/THIRD_PARTY_LICENSES.txt`, which can be read with:

```
docker run --rm brainchart-oos cat /srv/brainchart/THIRD_PARTY_LICENSES.txt
```
