# BrainChart: out-of-sample centile estimation

A Shiny app that scores new neuroimaging data against normative models of brain structure. For each participant and phenotype it estimates a centile and a z-score relative to the lifespan reference, after estimating and removing the offset of any acquisition site that was not part of the reference sample.

The app is set up for the sex-moderated BrainChart models (`BGDlab/sex_mod_braincharts`) and follows that repository's scoring pipeline (`scoring_new_data/oos_reference_scores.R`), so its scores match the published reference scores. Any sanitised GAMLSS model can also be loaded.

## Running the app

There are three ways to run it. The first is the simplest and needs only Docker.

### 1. Run the published image

Install [Docker Desktop](https://www.docker.com/products/docker-desktop/) (macOS or Windows) or Docker Engine (Linux), start it, then run:

```
docker run --rm -p 3838:3838 ghcr.io/brainchart/brainchart-oos:latest
```

and open http://localhost:3838 in a browser. Docker downloads the image the first time (about 1 to 2 GB) and picks the build for your machine (Intel/AMD or Apple Silicon/ARM). Stop the app with Ctrl+C.

For a reproducible analysis, use a fixed release instead of `latest`, for example `ghcr.io/brainchart/brainchart-oos:1.0.0`, and report that version. The available versions are listed under [Packages](https://github.com/brainchart/brainchart-oos/pkgs/container/brainchart-oos).

Useful options:

* to use port 8080 instead (if 3838 is taken): `-p 8080:3838`, then open http://localhost:8080;
* to make a local folder of models available in the app: `-v /path/to/models:/srv/brainchart/models:ro` (they are listed at start-up);
* to run in the background and restart with Docker: replace `--rm` with `-d --restart unless-stopped --name brainchart`, and stop it with `docker stop brainchart`.

The models themselves are not in the image: the app downloads the ones it needs from GitHub when you press "List models" and "Load models", so the machine needs internet access.

### 2. Build the image yourself

```
git clone https://github.com/brainchart/brainchart-oos.git
cd brainchart-oos
docker build -t brainchart-oos .
docker run --rm -p 3838:3838 brainchart-oos
```

The first build installs R 4.5.2 and all packages at fixed versions and compiles gamlss2, which takes several minutes (longer on Apple Silicon); later builds reuse the cached layers. The last build step runs the app's dependency checks and prints "Dependency checks passed". `docker compose up --build` does the same using `docker-compose.yml`. More options, including building an image with the models inside it for offline use (`--build-arg BUNDLE_MODELS=true`), are in [`docker/DOCKER.md`](docker/DOCKER.md).

### 3. Run in R

Requires R (4.3 or later). On macOS, gamlss2 is compiled from source and needs the gfortran installer from https://mac.r-project.org/tools/. In a fresh R session, install the packages in this order, so that remotes does not replace the pinned versions:

```r
install.packages(c("shiny", "bslib", "DT", "ggplot2", "plotly", "dplyr", "tidyr",
                   "data.table", "jsonlite", "markdown", "gamlss", "ggnewscale", "remotes"))
remotes::install_github("gamlss-dev/gamlss2@f34c74275db05bc3194ebea964f009eb87ab1f4d", upgrade = "never")
remotes::install_github("megardn/gamlss2charts@8ce31665a4fe8ffcdd7fd4686ace96c626dbbf31",
                        dependencies = FALSE, upgrade = "never")
remotes::install_github("BGDlab/gamlssTools@6a3793554a253f3cccbb86493c3f47c30c33ff82",
                        dependencies = FALSE, upgrade = "never", force = TRUE)
```

then restart R and, from the repository folder, run `shiny::runApp()`. At start-up `dependencies.R` checks the installed versions and stops with the exact install command if something is missing or incompatible.

## Using the app

1. **New data.** Upload a CSV with one row per scan and phenotype columns named as in the models (for BrainChart, see `scoring_new_data/data_dictionary.csv` in `BGDlab/sex_mod_braincharts`), or click "Use example data".
2. **Models.** Press "List models" (by default the BrainChart models on GitHub), choose uncorrected or brain-size-corrected models, and press "Load models". Leaving the phenotype box empty loads every phenotype that is a column of the data.
3. **Covariates.** Check the column mapping. Age and sex codes are computed from `age_years` (or `age_days`) and `sex` if left unmapped.
4. **Site adjustment.** Choose the site column (`study_site`) and, ideally, a reference group such as controls, from which each new site's offset is estimated.
5. **Estimate centiles.** The Summary tab shows how each site was handled; Centiles shows the population curves with each participant placed at their adjusted centile, and provides CSV downloads; Calibration checks that reference participants spread evenly across centiles within each site; Individual shows one participant across phenotypes.

New sites need at least 100 reference participants by default (as in the published pipeline); sites below the minimum are not scored. Rows outside a model's fitted age range are not scored either.

## Citing and licence

If you use the app, please cite the paper describing the models it applies:

> Gardner M, Dorfschmidt L, Zimmerman D, Shanmugan S, Seidlitz J, Bethlehem RAI, Pritschet L, Chen AA, Lifespan Brain Chart Consortium, Raznahan A, Shinohara RT, Alexander-Bloch A, Alzheimer's Disease Neuroimaging Initiative. Brain charts for neuroanatomical sex differences across the human lifespan. *bioRxiv* (2026). doi:[10.64898/2026.05.09.724029](https://doi.org/10.64898/2026.05.09.724029); [PMC13192866](https://pmc.ncbi.nlm.nih.gov/articles/PMC13192866/).

Releases of the software (Bethlehem RAI, Gardner M, Alexander-Bloch A, Seidlitz J) are archived on Zenodo with a DOI (10.5281/zenodo.25380236. ); please also cite the version you used (see `CITATION.cff` or "Cite this repository" on GitHub).

The app's own files are licensed under [CC BY-NC-ND 4.0](https://creativecommons.org/licenses/by-nc-nd/4.0/) (see `LICENSE`): they may be used and shared unchanged, with attribution, for non-commercial purposes. The R packages in the container image keep their own licences, listed with their source locations in `/srv/brainchart/THIRD_PARTY_LICENSES.txt` inside the image. The BrainChart models are not part of this repository and remain under their authors' terms.

---

## Technical details

### Models

Models are listed first and read only when loaded, so a repository of hundreds of models costs nothing until it is used. They can be listed from

* a GitHub link: a repository, a folder (`https://github.com/<owner>/<repo>/tree/<ref>/<folder>`) or a single file (a `blob` or `raw.githubusercontent.com` link). Branches and tags are resolved to a commit, and downloaded files are cached (in `tools::R_user_dir("brainchart", "cache")`, or `BRAINCHART_CACHE`). Folders are listed with the GitHub API, or with `git` if the API is unavailable or rate-limited; a `GITHUB_PAT` is used if set, and requests are retried anonymously if it is rejected;
* a local folder on the machine running the app (any `.rds` files below it); `models/` is listed automatically at start-up;
* uploaded `.rds` files.

The default link is `https://github.com/BGDlab/sex_mod_braincharts/tree/main/models_to_share` (set `BRAINCHART_MODEL_LINK` to change it). Pin a tag or commit in the link for reproducible results.

File names of the form `<phenotype>_split<A|B>_total<TRUE|FALSE>_sharing_model.rds` are recognised: the app offers uncorrected or brain-size-corrected models and, by default, scores each phenotype with both split models and averages their z-scores, the centile being `pnorm()` of the average, as in the published pipeline. Other files are treated as single models named by their file name.

An `.rds` file may hold a fitted `gamlss` or `gamlss2` model, or a list with `model`, optional `fit_data` and optional `label`. Sanitised models (`gamlssTools::sanitize_gamlss()`) are predicted data-free. Models with terms that cannot be reconstructed from stored coefficients (for example `fp()`, `cs()` or `poly()`) need their fitting data, bundled with the model or uploaded in the sidebar. Aliased (NA) parametric coefficients are set to zero on loading, matching `predict()`.

### Scoring

Rows from sites seen in training are scored with their stored site effect. For each new site the site effect is removed from every parameter that has one (`random(study_site)` in mu and sigma and, for some phenotypes, `study_site` as a fixed effect in nu) with `gamlssTools::predict_params(drop.term = )`, and one shift per affected parameter is re-estimated from that site's reference rows by gamlss2charts' `predict_score()` list method. Centiles of exactly 0 or 1 are clamped so that z-scores stay finite.

Checked on 16 December 2026 with gamlssTools `6a37935`, gamlss2charts `8ce3166` and gamlss2 `f34c742`: for the 11 phenotypes in the example data, scores for every row (510 at new sites, 63 at a training site) are identical to the pipeline's `score_pheno()`. In a simulation with known true centiles, three new sites with offsets of +8%, -6% and 0 were adjusted so that estimated and true z-scores correlated at 0.999 (mean absolute error below 0.05 SD), and a simulated group difference in a non-reference group was recovered to within 0.03 SD of its expected value. The same results were obtained with gamlssTools `e4aedda`.

### Covariates

The BrainChart models use `logAge_days` (log10 of post-conception age in days, i.e. postnatal age plus 280 days), `sexEffect` (-1 female, +1 male), `study_site`, an `fs_version_*` column and, for the brain-size-corrected models, `TBV`, `mean.CT` or `total.SA`. If left unmapped, the rules in `helpers/derived.R` compute the derived covariates from `age_days`, `age_years` or `age` (postnatal) and from `sex` or `sexMale`; the Summary tab reports what was computed. For participants born preterm, supply `logAge_days` from post-conception age yourself.

### Package versions

The app needs `predict_params()` from gamlssTools and the `predict_score()` list method from the `megardn/gamlss2charts` build at `8ce3166` (open as pull request 7 on andy1764/gamlss2charts), and `dependencies.R` checks for both at start-up. gamlss2 must be the commit gamlss2charts pins (`f34c742`): in later gamlss2 versions `predict(type = "link")` includes model offsets, so the population offsets would be counted twice and every new-site centile would collapse towards 0; the start-up check stops the app rather than return such scores. New-site scoring also requires each model's link functions to match gamlss2's for its family; the BrainChart models (BCTo: log, log, identity, log) do.

The container image pins the same commits as the sex_mod_braincharts scoring pipeline and installs them from source archives, without the GitHub API, so builds are not affected by its rate limit. distributions3 is installed at 0.3.0, as gamlss2 requires, because the image's CRAN snapshot predates it.

### Models sanitised with earlier gamlssTools

Current gamlssTools rebuilds `pb()` smooths from their B-spline coefficients and needs each smooth's fitted covariate range and each factor's contrast coding, which the earlier `sanitize_gamlss()` did not store. `helpers/compat.R` upgrades such models on loading: the range is recovered from the stored interpolation grid, the rebuilt smooth is checked against the stored spline (to within 1e-3 on the link scale) and default treatment contrasts are assumed. Scores then agree with the earlier gamlssTools to within about 1e-6 inside each model's fitted range. Re-running `sanitize_gamlss()` on the original fits with current gamlssTools avoids the need for this.

### Releases and images

Publishing a release on GitHub runs `.github/workflows/docker-publish.yml`, which builds the image natively for amd64 and arm64 and publishes it as `ghcr.io/brainchart/brainchart-oos` with tags for the version (e.g. `1.0.0`, `1.0`) and `latest`; Zenodo archives the release. If the repository variable `PUBLISH_OFFLINE` is `true`, an image with the models inside it is also published as `ghcr.io/brainchart/brainchart-oos-offline` (the models' version is set by the variable `MODEL_REF`).

### Layout

```
global.R, ui.R, server.R   app
dependencies.R             package checks run at start-up
helpers/sources.R          listing and downloading models (GitHub, local folder, upload)
helpers/models.R           loading and describing models
helpers/compat.R           bridges model formats between gamlssTools versions
helpers/scoring.R          scoring, site adjustment, population centile curves
helpers/derived.R          rules for computed covariates (log age, sex code)
models/                    optional local model folder, listed at start-up
data/                      example out-of-sample data
scripts/                   simulates the example data from the BrainChart models
www/, about.md             styling and the app's method notes
Dockerfile, docker/        container build; docker-compose.yml
.github/workflows/         image build and publication on release
```

The app calls some internal gamlssTools functions (`.datafree_eligible_gamlss`, `.known_levels_gamlss`, `.pb_spec`, `.pb_eval`, `.bbase`, `.smooth_ctrl_args`) to check data-free eligibility, identify sites seen in training and upgrade older models. They may change between gamlssTools versions; `dependencies.R` checks the exported functions the app relies on.
