### What the app does

Each loaded model is a GAMLSS normative model fitted to a reference population. By default the app uses the sex-moderated BrainChart models of Gardner et al. (BGDlab/sex_mod_braincharts) and follows that repository's scoring pipeline: each phenotype is scored with the models fitted on both split halves of the reference data, and their z-scores are averaged. Uploaded data are scored against it, and every observation receives a centile and the corresponding standardised score (`qnorm(centile)`).

Most new datasets come from studies or scanners that were not part of the reference sample. Their offset is not known in advance, so it is estimated from the new data and removed before scoring. The site effect is removed from each parameter with `gamlssTools::predict_params()`, and `gamlss2charts::predict_score()` re-estimates one shift per affected parameter from the new site's data. The offset is estimated within each new batch, by default from all of its participants, or only from a reference group (typically controls) when one is chosen. That offset is then applied to every participant in the batch, so group differences between patients and controls are preserved. Batches seen during training keep their stored effect.

### Practical guidance

- Offsets are only as good as the reference sample behind them. Batches with fewer reference participants than the chosen minimum are not scored.
- Reference participants should be representative of the reference population. Estimating offsets from a whole batch that is dominated by a clinical group will absorb part of the clinical effect into the offset.
- Check the Calibration tab: within each batch the reference participants should be spread evenly across centiles.
- Covariates should lie within the range of the training data; extrapolated centiles are flagged in the messages.

### Models

Models in `models/` are loaded at start-up, and more can be added from the sidebar. An `.rds` file may contain a fitted `gamlss` or `gamlss2` model, a list with `model`, optional `fit_data` and optional `label`, or a named list of either. Single models are labelled by file name. Covariates such as log age or a 0/1 sex code can be computed from raw columns using the rules in `helpers/derived.R`. Models passed through `gamlssTools::sanitize_gamlss()` can be shared without the training data and are predicted data-free. Models with terms that cannot be reconstructed from stored coefficients (for example `fp()`, `cs()` or `poly()`) need their fitting data, either bundled with the model or uploaded in the sidebar.

### Software

Out-of-sample estimation: [gamlssTools (dev)](https://github.com/BGDlab/gamlssTools/tree/dev) and [gamlss2charts (dev)](https://github.com/andy1764/gamlss2charts/tree/dev). Models: [sex_mod_braincharts](https://github.com/BGDlab/sex_mod_braincharts), which are not part of this app and are not covered by its licence. The app is licensed under [CC BY-NC-ND 4.0](https://creativecommons.org/licenses/by-nc-nd/4.0/); the R packages it uses keep their own licences.
