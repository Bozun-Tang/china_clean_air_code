# Data access

Every input is a publicly available secondary dataset. None of the third-party data are redistributed in this release; the table below says where each comes from, how to obtain it, where to put it, and which scripts use it. `bash R/01_fetch_inputs.sh` downloads the items that need no registration (items 3-7). `data_meta/expected_downloads.csv` lists the file names, sizes and checksums of the files we used, so that you can compare your copies with ours.

## 1. GBD 2023 estimates — GBD Results Tool (free IHME account required)

Tool: <https://vizhub.healthdata.org/gbd-results/>. Choose base *GBD 2023*. Each query is exported as a zip containing one CSV; put each export in its own folder under `data_raw/gbd2023/` with the folder name given below (the file name inside does not matter). Age groups are the tool's own age groups.

| Folder | Location | Measure · metric | Cause | Age | Sex | Year | Risk | Rows |
|---|---|---|---|---|---|---|---|---|
| `q1_deaths_num/` | China | Deaths · Number | Cardiovascular diseases (491), ischemic heart disease (493), stroke (494), hypertensive heart disease (498), COPD (509), lower respiratory infections (322), tracheal, bronchus and lung cancer (426), diabetes mellitus (587) | all age groups | Both, Male, Female | 1990–2023 | none | 36,822 |
| `q2_yll_num/` | China | YLLs · Number | same eight causes | all age groups | Both, Male, Female | 1990–2023 | none | 36,822 |
| `q5_attr_deaths_num/` | China | Deaths · Number | seven causes (the eight of q1 without hypertensive heart disease) | 20 age groups | Both, Male, Female | 2011–2023 | Ambient particulate matter pollution (rei 86) | 4,563 |
| `q7_population/` | China | Population · Number | — | all ages, including single years | Both, Male, Female | 1990–2023 | — | 13,974 |
| `in1_deaths/` | India | Deaths · Number | same eight causes | 22 age groups | Both, Male, Female | 2011, 2013, 2017, 2020, 2023 | none | 2,340 |
| `in5_attr/` | India | Deaths · Number | the same seven causes as q5 | 22 age groups | Both, Male, Female | 2011, 2013, 2017, 2020, 2023 | Ambient particulate matter pollution (rei 86) | 1,755 |
| `in7_population/` | India | Population · Number | — | 22 age groups | Both, Male, Female | 2011–2023 | — | 819 |
| `multi/<tag>_deaths/` | one of Singapore (69), Belgium (76), Luxembourg (87), France (80), Czechia (47), Slovakia (54); `tag` = `sg`, `be`, `lu`, `fr`, `cz`, `sk` | Deaths · Number | IHD (493), stroke (494), COPD (509), lung cancer (426), LRI (322), diabetes mellitus (587) | 2–4 years and 5–9 … 80+ (17 groups) | Both | 2013, 2023 | none | 154 per country |
| `multi/<tag>_attr/` | same six countries | Deaths · Number | same six causes | same 17 groups | Both | 2013, 2023 | Ambient particulate matter pollution (rei 86) | 154 per country |
| `multi/hap/` | China; India | Deaths · Number | same six causes | All ages | Both | 2011–2023 | Household air pollution from solid fuels (rei 87) | 156 |
| `cn_dementia_deaths_543/` | China | Deaths · Number | Alzheimer's disease and other dementias (543) | 40–44 … 90–94, 80+, All ages | Both, Male, Female | 2011–2023 | none | 507 |

The whole set is about 99,600 rows. The Results Tool caps downloads at 100,000 rows per account for one GBD release, so one account is enough, with little to spare. The exact parameters of the China and India queries are also in `data_meta/gbd_query_spec.csv`; the other queries are given in the table above. `R/20_gbd_load.R` reads, standardises and checks each export and writes a report; why five reports end with `CHECK NEEDED` is explained in the README.

Terms of use. IHME data are provided under the IHME Free-of-Charge Non-Commercial User Agreement (<https://www.healthdata.org/Data-tools-practices/data-practices/ihme-free-charge-non-commercial-user-agreement>): non-commercial use only; results of analyses may be published with the portions of the data that are necessary; the data sets themselves may not be hosted for download by others. This is why the exports and the cell tables built from them are not included here. Any publication using them must carry the source identifier given in the README.

## 2. GBD 2023 exposure and risk curves — GHDx record 594794 (free IHME account required)

Record: *GBD 2023 Air Pollution Exposure Estimates and Risk Curves 1990–2023*, DOI <10.6069/K4TW-Q814>, <https://ghdx.healthdata.org/record/ihme-data/gbd-2023-air-pollution-exposure-estimates-1990-2023>. Download the record's files and place them as follows.

| File from the record | Put in | Used by | Needed for |
|---|---|---|---|
| `IHME_GBD_2023_AIR_POLLUTION_1990_2023_PM_Y20250930.CSV` (summary table of ambient PM2.5 by location and year) | `data_raw/gbd2023/ghdx_pm_x/` | R/23, R/38, R/48, R/50, R/59, R/63, R/64, R/67, R/78, R/84, R/85, R/89, R/90 | required |
| the seven `…_PM_RR_<CAUSE>_MEAN_….CSV` files (IHD, stroke, LRI, dementia, COP, diabetes, lung cancer; inside `IHME_GBD_2023_AIR_POLLUTION_1990_2021_RR_CURVES.zip`) | `data_raw/gbd2023/ghdx_rr_x/` | R/26 | required |
| `IHME_GBD_2021_AIR_POLLUTION_1990_2023_CODEBOOK_Y2024M06D06.CSV` | `data_raw/gbd2023/ghdx_codebook/` | R/24 (R/85 reads the table it builds) | optional: R/24 rebuilds `data_meta/gbd2023_ghdx_location_crosswalk.csv` from it; the rebuilt table is shipped |
| annual PM2.5 GeoTIFFs `IHME_GBD_2023_AIR_POLLUTION_1990_2023_PM_<YEAR>_Y2025M02D13.TIF` for 2011, 2012, 2013, 2017 (inside `IHME_GBD_2023_AIR_POLLUTION_1990_2023_PM.zip`) | `data_raw/gbd2023/ghdx_pm_x/` | R/34, R/39 | required for the `global` stage (grid comparisons, Appendix 3) |

In our download of the archive, the 2023 GeoTIFF of this record is consistent with a transposed georeferencing (Appendix 3 of the paper) and is skipped by the scripts. The same terms of use as in section 1 apply.

## 3. GBD 2019 risk curves — GHDx record (DOI 10.6069/KHWH-2703; free IHME account required)

Record: *GBD 2019 Particulate Matter Risk Curves*. Unpack `IHME_GBD_2019_PM_RISK_SUMM.zip` into `data_raw/gbd2019_pm_risk/`. Used by R/64 (age-specific anchoring, Appendix 7) and R/67 (the 2019-curve part of the reference-country calculation).

## 4. GBD 2021 location hierarchy — GHDx (free IHME account required; optional)

File `GBD_2021_GBD_LOCATION_HIERARCHY_Y2024M05D16.XLSX` into `data_raw/gbd2023/ghdx_location_hierarchy/`. `py/location_level3.py` rebuilds `data_meta/gbd2021_location_hierarchy_level3.csv` (the 204 countries and territories) and `data_meta/gbd2021_location_hierarchy_all.csv` (all 818 locations with their level) from it. Both files are shipped, so the download is optional: the `gbd` stage rebuilds them only when the file is present.

## 5. ACAG satellite PM2.5 V6.GL.03 (no registration)

Source: <https://satpm.org/>; cite Shen et al. 2024 (ACS ES&T Air, DOI 10.1021/acsestair.3c00054). The product is registered as CC BY 4.0 in the AWS Open Data Registry, the Google Earth Engine Community Catalog and the World Bank Data Catalog; the project's own website does not display a licence statement. Downloaded by `R/01_fetch_inputs.sh` into `data_raw/acag_v6gl03_c0p10/` (provincial summary table and 0.1° annual Asia rasters 1998–2024) and `data_raw/acag_v6gl03_c0p10_gl/` (global rasters). Used by R/03, R/39, R/51, R/55, R/58, R/62, R/66.

## 6. Homogenised station PM2.5 in China, 2015–2019 (no registration; CC BY 4.0)

Bai K, Li K, Wu C, et al. Earth Syst Sci Data 2020;12:3067–3080; PANGAEA DOI <10.1594/PANGAEA.917557>. Downloaded by `R/01_fetch_inputs.sh` and unpacked into `data_raw/cnemc_pangaea/extracted/PM2.5 data in China/`. Used by R/66.

## 7. Boundaries, population weights and the World Bank indicators (no registration)

- Natural Earth 10m admin-1 states and provinces (public domain; no attribution required), <https://www.naturalearthdata.com/>, into `data_raw/boundaries/ne_10m_admin_1/`. Used by R/03, R/39, R/51, R/59.
- DataV GeoAtlas national boundary file (Aliyun, `areas_v3/bound/100000_full.json`), into `data_raw/boundaries/`. Used by R/03 as a cross-check of the boundary source.
- World Bank indicator EG.CFT.ACCS.ZS, access to clean fuels and technologies for cooking (CC BY 4.0, World Bank Terms of Use for Datasets), <https://data.worldbank.org/indicator/EG.CFT.ACCS.ZS>; fetched by `py/fetch_worldbank.py`. Used by R/78.
- World Bank indicator SP.POP.TOTL, population, total, for 2023 (CC BY 4.0), <https://data.worldbank.org/indicator/SP.POP.TOTL>; fetched by `py/fetch_worldbank.py --pop`. Used by R/89, through `py/gbd204_iso3.py`, to define the group of countries with populations of 50 million or more.
- Provincial populations: the ACAG summary table carries yearly provincial populations, which are the weights of the satellite national series and of the provincial panel.

## 8. Compiled by the authors (included in the release)

- `data_meta/gbd_query_spec.csv` — the Results Tool queries of section 1 (China and India); `R/20_gbd_load.R` checks each export against its row.
- `data_meta/gbd2021_location_hierarchy_level3.csv`, `data_meta/gbd2021_location_hierarchy_all.csv` — the GBD 2021 locations with their level (the 204 countries and territories; all 818 locations), read off the hierarchy file of section 4; shipped so that the scripts run without that file.
- `data_meta/gbd204_iso3_worldbank.csv` — the 204 GBD countries and territories with their ISO3 codes of the World Bank (172 matched on the name, 28 by hand, 4 without a World Bank code), built by `py/gbd204_iso3.py`; shipped so that the `global` stage runs without the World Bank country list.
- `data_meta/gbd2023_ghdx_location_crosswalk.csv` — the 770 locations of the exposure archive's codebook with their GBD location ids, read off the codebook of section 2; shipped so that the scripts run without that file.
- `data_meta/gemm_params.csv` — GEMM parameters transcribed from Table S2 of Burnett et al. 2018 (PNAS 115:9592–9597), in the version that includes the China Male cohort (see `R/29_gemm_curves.R`).
- `data_meta/province_crosswalk.csv` — provincial codes and names across the boundary and satellite products.
- `data_processed/policy_targets.csv`, `data_processed/policy_sources.csv` — provincial PM2.5/PM10 targets of the 2013 action plan and the 2014 responsibility documents, with the sources checked.
- `data_meta/ground_refs_2017/` — official city and provincial PM2.5 values with their sources, used for the ground comparisons.
- `aggregates/` — four small files with open licences (the satellite national exposure series; World Bank indicators: access to clean cooking for China and India and for the six reference countries, and the 2023 population of all economies). The national exposure series taken from the GBD exposure archive are IHME data and are not part of the release; `R/23_national_exposure.R` rebuilds them (`data_processed/gbd2023/expo_national_gbd.csv`, `expo_national_india_gbd.csv`) from the archive's summary CSV in the `inputs` stage.
