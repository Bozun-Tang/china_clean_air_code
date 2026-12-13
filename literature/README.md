# Literature search

This directory holds the literature searches behind the Research in context panel of the paper and Appendix 12 and Table S7 of its supplementary material. The searches were run in Europe PMC (<https://europepmc.org>) on December 5, 2026. Set A covers the questions of the paper, and sets B and C the attribution question that its Research in context panel and Discussion 4.3 state and that a companion paper in preparation examines in full. They were not a systematic review; Appendix 12 states what was and was not done.

## Scripts

Python 3, standard library only. Each script queries the Europe PMC REST API (`https://www.ebi.ac.uk/europepmc/webservices/rest/search`), so it needs network access, and writes into `output/multi_audit/` relative to the directory it is run from. Run them from the root of this release:

```bash
python -I literature/novelty_ms1.py     # set A of Table S7 (this paper): mortality avoided by China's PM2.5 decline
python -I literature/novelty_ms2.py     # set B of Table S7: how the published ambient attribution moves during a household-fuel transition
python -I literature/novelty_ms2b.py    # set C of Table S7: whether any study quantifies the reallocation; also the core records of the papers read for set B
python -I literature/novelty_ms1b.py    # core records of the papers whose abstracts were read for set A
```

The query strings are the `Q` / `QUERIES` dictionaries in the scripts and are listed verbatim in Table S7, in the same order (A1–A6, B1–B6, C1–C6). The keys of the dictionaries are the names the scripts and the records use for the queries. Records are sorted by citation count, and at most 50 (set A) or 40 (sets B and C) are retrieved per query; one query of set A (A3 in Table S7, `m3_gbd_china_pm_burden` in the scripts) had 64 hits, so 50 were retrieved. Comments in the scripts are in Chinese. Re-running a script gives different counts as the literature grows.

## Records (`records/`)

| File | Content |
|---|---|
| `novelty_hits_ms1.json` | Set A: 113 unique records; for each, the bibliographic fields Europe PMC returns (title, authors, journal, year, DOI, PMID, citation count; author strings are cut at 60 characters) and the queries that retrieved it |
| `novelty_hits.json` | Set B: 47 unique records, same fields |
| `novelty_hits_b.json` | Set C: 10 unique records, same fields |
| `closest_records_ms1.json`, `closest_records_ms2.json` | Bibliographic details (without abstracts) of the 16 and 8 papers whose abstracts were read |
| `search_log_set_b_20261205.txt` | Console log of set B with the hit count of each query, the run whose counts Table S7 gives for that set |

The number of records retrieved by each query equals the count in Table S7, with the one exception above; this is checked when the release is built. The abstracts themselves are not redistributed; they can be retrieved by PMID through the Europe PMC API.

Bibliographic data in `records/` come from Europe PMC. Their copyright remains with the original authors and publishers; they are not covered by the licence of the code.

## Relation to the authors' working copy

In all four scripts the console output is set to replace characters it cannot encode, so that a run does not stop on a console that is not UTF-8 (for example a Chinese-language Windows console). Two scripts differ further. `novelty_ms1b.py` no longer downloads the supplementary files of the GBD 2023 capstone paper (IHME data, not redistributed), and `novelty_ms2.py` no longer retrieves the full text of one report that was read to check a definition. Neither step belongs to the search; the search code is unchanged. The working directory also held Crossref metadata and logs from checking the reference list, which are not part of the search and are not included.
