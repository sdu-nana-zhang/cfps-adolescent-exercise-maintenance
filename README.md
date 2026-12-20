# CFPS parental exercise and adolescent exercise maintenance

Analysis code for the 2018, 2020 and 2022 China Family Panel Studies.

## Data

Obtain the following files from [CFPS](https://www.isss.pku.edu.cn/cfps/) and place them in `data/`:

- cfps2018person_202012.dta
- cfps2020person_202306.dta
- cfps2020famconf_202306.dta
- cfps2020famecon_202306.dta
- cfps2022person_202410.dta

## Analysis

R 4.6.0. From the repository root:

```r
install.packages(c("haven", "dplyr", "readr", "tibble", "sandwich", "survey", "tidyselect"))
source("run.R", encoding="UTF-8")
```

Set `CFPS_DATA_DIR` and `CFPS_OUT_DIR` to override the default directories. Aggregate output is written to `results/`.

- `R/01_primary.R`: sample construction, primary and secondary outcomes, sensitivity models, supplementary analyses.
- `R/02_prior_exercise.R`: adjustment for 2018 exercise history.
- `R/03_transitions.R`: exploratory transition and interaction models.
- `R/04_transition_sensitivity.R`: exploratory weighting, questionnaire and parental pattern analyses.

## Figures

Install Python packages with `pip install -r requirements.txt`. Set `FIGURE_FONT_DIR` to a directory containing Arial (`arial.ttf`, `arialbd.ttf`). After running the R analysis, run the four scripts in `figures/` from the repository root.
