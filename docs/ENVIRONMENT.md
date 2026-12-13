# Environment

The results in the paper were produced with the following software. The exact versions matter only for the Monte Carlo draws: the seeds are fixed, so the same versions reproduce `reference_outputs/` exactly; other versions may change the draws within their sampling error.

- R 4.6.1 (2026-06-24 ucrt) (x86_64-w64-mingw32); Python 3.11.9 (standard library only)
- System libraries: GDAL 3.12.1, GEOS: 3.14.1, PROJ: 9.7.1, UDUNITS: NA

- The package binaries in the last column were built under R 4.6.1, R 4.6.2 and run under R 4.6.1; R prints a load warning for them, with no effect on the results.

| R package | Version | Binary built under |
|---|---|---|
| data.table | 1.18.6.1 | R 4.6.2 |
| jsonlite | 2.0.0 | R 4.6.2 |
| terra | 1.9.60 | R 4.6.2 |
| sf | 1.1.3 | R 4.6.2 |
| exactextractr | 0.10.1 | R 4.6.2 |
| ggplot2 | 4.0.4 | R 4.6.2 |
| patchwork | 1.3.2 | R 4.6.2 |
| CVXR | 1.9.3 | R 4.6.2 |
| ECOSolveR | 0.6.2 | R 4.6.2 |
| Matrix | 1.7.5 | R 4.6.1 |
