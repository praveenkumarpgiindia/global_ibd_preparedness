# Global IBD preparedness

Analysis code for the Global IBD preparedness manuscript, including R tables and figures and independent Python checks. Participant-level data are not included.

## Run in RStudio

1. Open `IBD_Preparedness.Rproj`.
2. Place the original survey export at `data_private/raw_survey.csv`, retaining its three header rows.
3. Run:

```r
source("install_dependencies.R")
source("run_all.R")
```

Results are saved in `outputs/`. The map is skipped if its optional geography file is unavailable; the remaining outputs are generated normally.

## Python verification

After the R run:

```sh
python -m pip install -r python/requirements.txt
python python/verify_independent.py
```
