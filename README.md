# Analysis code for "Ambient-PM2·5-attributable deaths avoided by China's PM2·5 decline, 2013–2023: a counterfactual estimate from GBD 2023 with a global benchmark"

Code, run order, data dictionary and reference outputs for the paper

> Ambient-PM2·5-attributable deaths avoided by China's PM2·5 decline, 2013–2023: a counterfactual estimate from GBD 2023 with a global benchmark
> Manuscript version v0.33 (submitted to *The Lancet Regional Health – Western Pacific*)
> Corresponding author: [to be completed by the authors]  ·  Release version 1.0.0 (2026-12-13)

## What is here

| Path                                        | Content                                                                                                                                                                                                                                              |
| ------------------------------------------- | ---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `run_all.sh`                                | Master script: reproduces every number, table and figure from the third-party inputs, in dependency order                                                                                                                                            |
| `R/`, `py/`                                 | Analysis scripts (R and Python), numbered in order of execution; see `docs/SCRIPTS.md`                                                                                                                                                               |
| `docs/DATA_ACCESS.md`                       | Every input: source, how to obtain it, where to put it, terms of use                                                                                                                                                                                 |
| `docs/DATA_DICTIONARY.md`                   | Every output table, its fields, units and where it appears in the paper                                                                                                                                                                              |
| `docs/OUTPUT_INDEX.md`                      | Output table → table, figure or appendix of the paper                                                                                                                                                                                                |
| `docs/SCRIPTS.md`                           | What each script does, its inputs and outputs                                                                                                                                                                                                        |
| `docs/ENVIRONMENT.md`                       | Software and package versions used                                                                                                                                                                                                                   |
| `data_meta/`, `data_processed/` (two files) | Small tables compiled by the authors (query specifications, curve parameters, boundary look-ups, policy targets)                                                                                                                                     |
| `aggregates/`                               | Four small files compiled from sources with open licences (the satellite national exposure series; World Bank indicators: access to clean cooking for China and India and for the six reference countries, and the 2023 population of all economies) |
| `reference_outputs/`                        | The output tables and figures as produced by `run_all.sh` with the data we used                                                                                                                                                                      |
| `literature/`                               | The literature searches behind the Research in context panel and Appendix 12 (scripts and the citation records they retrieved); see `literature/README.md`                                                                                           |

## What you need

- R 4.6 or later with the packages listed in `docs/ENVIRONMENT.md` (`Rscript R/00_install_pkgs.R [library]` installs them), GDAL/GEOS/PROJ/UDUNITS/NetCDF system libraries for `sf`, `terra` and `units`, and Python 3 (standard library only).
- The third-party inputs in `data_raw/`. `bash R/01_fetch_inputs.sh` downloads those that need no registration (satellite PM2.5, boundaries, station data, World Bank indicators). The GBD inputs require a free IHME account; `docs/DATA_ACCESS.md` gives the exact queries. None of the third-party data are redistributed here.

## How to reproduce

```bash
bash R/01_fetch_inputs.sh        # inputs that need no registration
# ... place the GBD downloads as described in docs/DATA_ACCESS.md ...
bash run_all.sh                  # all stages, in order
bash run_all.sh test             # self-tests only (synthetic data; works before any download)
bash run_all.sh engine figures   # or selected stages
```

Stages, in dependency order: `test`, `inputs`, `gbd`, `cells`, `countries`, `engine`, `province`, `global`, `india`, `figures`. All paths are relative to this directory; results are written to `data_processed/` and `output/`, logs to `logs/`. `S` sets the number of Monte Carlo draws (default 2,000, the value used in the paper); seeds are fixed, so a run with the same software reproduces the tables in `reference_outputs/` exactly. The figures are the same drawings; their files can differ in the antialiasing of text, which depends on the machine. The `engine` stage is the slowest one (Monte Carlo draws); the `province` stage extracts raster values for 31 provinces over 27 years. The master script creates the output folders, so the stages can also be run singly.

The scripts are called as `Rscript` and `python`. On Windows, R does not add itself to `PATH`, so either add the R `bin` folder to `PATH` or set `RSCRIPT` to the full path of `Rscript.exe` (in Git Bash: `RSCRIPT="<R folder>/bin/Rscript.exe" bash run_all.sh test`); if the packages were installed into a library of their own (`Rscript R/00_install_pkgs.R <library>`), set `R_LIBS_USER` to that folder in the same way. Several exports of one query may be placed in the same folder; the reader takes every CSV and zip it finds there.

The `test` stage checks the two pieces of code everything else relies on: the avoided-death calculation (`R/22`, thirteen comparisons with closed-form solutions) and the reader for Results Tool exports (`R/20a`, synthetic files in the layouts the tool produces, including a zip archive, with deliberately planted errors that must be detected).

## Reading the report of the export reader

`R/20_gbd_load.R` writes a report for every export (`data_processed/gbd2023/<query>_report.txt`). With the queries of `docs/DATA_ACCESS.md`, five exports (`q1`, `q2`, `q5`, `in1`, `in5`) end with `VERDICT: CHECK NEEDED` and two (`q7`, `in7`) with `VERDICT: PASS`. The only item behind `CHECK NEEDED` is the completeness of the grid: the Results Tool returns no row where an estimate does not exist (for example, no ambient-PM attribution below age 25 for ischaemic heart disease, stroke, COPD, lung cancer and diabetes, and no deaths from these causes in the youngest age groups), and the checker counts each such empty cell of the cause × age × sex × year grid as missing. Every other check passes for all seven exports: no duplicates, no missing values, lower ≤ value ≤ upper, Both = Male + Female and All ages = sum of the age groups (no mismatch), and every year, sex, cause, measure and risk of the query specification is present. The same reports are in `reference_outputs/load_reports/`.

## Literature search

The Research in context panel and Appendix 12 rest on three sets of queries run in Europe PMC on December 5, 2026 (Table S7 of the supplementary material: set A for the questions of this paper, and sets B and C for the attribution question that its Research in context panel and Discussion 4.3 state and that a companion paper in preparation examines in full). `literature/` holds the scripts that ran them and the citation records they retrieved, without abstracts. Running a script queries the Europe PMC API, so it needs network access, and counts will differ as the literature grows. `literature/README.md` describes the files.

## How the analysis is organised

1. **Inputs.** GBD Results Tool exports are read and checked (`R/20`, `R/25`); the public risk curves are assembled (`R/26`), the GEMM curves built (`R/29`); national exposure series are extracted (`R/23`, `R/55`).
2. **Cell tables.** Deaths, population, published attribution and exposure are joined into cells of year × sex × age group × cause, with five counterfactual exposure scenarios (`R/27` for China, `R/36` for India). Lung cancer uses a moving average of exposure; the 10-year window is the main specification (`cells_lag10.csv`), windows of 1, 5, 15 and 20 years are the sensitivity analysis.
3. **Avoided deaths** (Results 3.1 and 3.3–3.5 of the paper). The core calculation in `R/gbd_burden.R`: avoided deaths = deaths × (PAF₀ − PAF_obs), with PAF₀ anchored to GBD's own attribution. The six methods of the paper (`R/49`; outputs in `output/engine_matrix/`, column `engine`), life-years (`R/56b`), by-cause and rate tables (`R/56`, `R/53`), the matched-scope check (`R/63`), sensitivity analyses (`R/64`, `R/83`, `R/62`), intervals under correlated death-count errors (`R/86`), the curves applied province by province (`R/87`), ground-station adjudication of the 2013 level (`R/66`), forward ladders (`R/49`, `R/30`, `R/70`).
4. **Attribution decomposition** (Results 3.6 of the paper). The published ambient-PM attribution is the ambient share of a joint ambient-plus-household attribution (`R/78`); the share is compared with what the public curves require in six countries where household solid-fuel use is negligible (a supportive check on two endpoint years), with the implied-exposure calculation of Appendix 5 (`R/67`, `R/69`, `R/71`); Singapore diagnostics (`R/84`); composition (`R/60`).
5. **Context.** Exposure trajectories and the 204-country ranking with rank probabilities (`R/38`, `R/48`, `R/50`, `R/51`), the ranking among the countries with populations of 50 million or more (`py/gbd204_iso3.py`, `R/89`), the exposure differences between China and India with intervals (`R/90`), a census of the locations contained in the exposure archive (`R/85`), breakpoint scans (`R/43`), the synthetic control for Beijing–Tianjin–Hebei (`R/58`, `R/82`), grid comparisons (`R/34`, `R/39`).
6. **Figures.** `R/59` (Figures 1–5 and Supplementary Figure S5) and `R/79` (Supplementary Figure S2); Supplementary Figure S7 is drawn by `R/82`; Supplementary Figures S1, S3, S4, S6 and S8–S10 are drawn by `R/88` from the output tables of the preceding stages, without a new analysis.

Units: counts are deaths or life-years; exposure is in µg/m³. Conventions for the method letters (A–E) and the uncertainty intervals are defined at the top of `docs/DATA_DICTIONARY.md`.

## Relation to the authors' working copy

This release is a cleaned copy of the code that produced the paper. It differs from the working copy in these ways. Paths are relative and machine-independent. Four helper steps that were run as ad-hoc commands are now scripts (`R/23`, `R/28b`, `py/fetch_worldbank.py`, `py/location_level3.py`) and reproduce the earlier files byte for byte. The ranking among the countries with populations of 50 million or more, added in manuscript v0.26, is scripted from the start (`py/fetch_worldbank.py --pop`, `py/gbd204_iso3.py`, `R/89`). A census of the locations in the exposure archive, whose counts Appendix 3 of the paper quotes, is now a script with output tables (`R/85`). Every script creates the output folder it writes to. The query specification shipped here lists only the queries the analysis uses. The scripts for analyses that belong to a companion paper (an implied-exposure figure, an "audit-consistent" specification, a level-ratio check) and an early exploratory ranking over all identifiers of the archive, superseded by the 204-country ranking, are not included. `R/64` reads the 5-year lung-cancer window from the correct table (an earlier copy of the sweep table repeated the 10-year value in its 5-year row; the paper's numbers were not affected). The three Shapley shares of the variance (Appendix 7) are computed by `R/64` on the 10-year-window cells, and the script asserts that they add to one; an indexing fault in an earlier copy of that loop had left them adding to 0·67 in the saved table. The self-test of the export reader was rebuilt so that it runs on any platform and covers the zip layout, the age additivity and a year list in the query specification. Apart from the variance shares, none of these changes alters a number reported in the text or tables of the paper. The literature-search scripts in `literature/` differ from the working copies only by two one-off steps that were removed (the download of the supplementary files of the GBD 2023 capstone paper and the retrieval of one report's full text), neither of which belongs to the search, and by one line that keeps them from stopping on a console that is not UTF-8.

Figure 1 in `reference_outputs/` is the figure of the paper: the lines of panel A are the point estimates of the 10-year window, the axis titles are set on two lines, and panel C omits diabetes mellitus (below 0·1 thousand per year). In Figure 4 the provincial map uses the unmodified national standard map (`data_raw/boundaries/datav_100000_full.json`, which also provides the nine-dash line and the Taiwan, Hong Kong, and Macao outlines for the grey no-data rendering and the South China Sea inset).

## Licence and attribution

Code and the tables compiled by the authors will be released under the MIT License (see `LICENSE`).

Third-party data keep their own terms; none are redistributed here. GBD 2023 estimates, the GBD exposure archive and the GB D 2019 risk curves are © Institute for Health Metrics and Evaluation, provided under the IHME Free-of-Charge Non-Commercial User Agreement (<https://www.healthdata.org/Data-tools-practices/data-practices/ihme-free-charge-non-commercial-user-agreement>). The tables in `reference_outputs/` are results of this study that are derived from them; they are made available for non-commercial use on the same basis.

> *Source: Institute for Health Metrics and Evaluation. Used with permission. All rights reserved.*

The ACAG V6.GL.03 satellite product is registered as CC BY 4.0 (AWS Open Data Registry, Google Earth Engine Community Catalog and World Bank Data Catalog); the project's own website does not display a licence statement. The World Bank indicators are CC BY 4.0 (World Bank Terms of Use for Datasets). Natural Earth boundaries are in the public domain, and attribution is not required. The station dataset is published in Earth System Science Data (Bai et al. 2020; PANGAEA, CC BY 4.0). The GEMM parameters are from Burnett et al. 2018 (PNAS). Full citations are in the reference list of the paper.

## Citation

Please cite this work using the information provided in `CITATION.cff`.

