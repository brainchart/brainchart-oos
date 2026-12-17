Put .rds model files here (or mount a folder here in the container) and they
are listed automatically when the app starts. Models can also be listed from a
GitHub link or uploaded in the app.

For an offline copy of the BrainChart models:

    git clone --filter=blob:none --no-checkout https://github.com/BGDlab/sex_mod_braincharts.git
    cd sex_mod_braincharts
    git sparse-checkout set --no-cone '/models_to_share/'
    git checkout main

then point the app's local folder at sex_mod_braincharts/models_to_share.
