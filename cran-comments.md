## Update: v1.3.0

This updates the CRAN version 1.2.0 and fixes the BLIS additional issue
(r-devel, Fedora, 2026-12-08): a test of `calculate_regression(fit_type = "auto")`
used noise-free data, and the choice between the linear and quadratic fit was
decided by rounding noise that depends on the BLAS. Fits with a residual sum of
squares at rounding level are now treated as exact, so the linear fit is kept on
every BLAS. Checking under ATLAS found a similar case for constant readings (R² was
`NaN`), which is fixed the same way. The release also carries changed defaults in
`calculate_regression()`; NEWS.md lists all changes.

### Notes on `\dontrun` in examples

Plot function examples (`plot_point`, `plot_line`, `plot_box`, `plot_bar`,
and related scale/palette functions) are wrapped in `\dontrun{}` because they
set `family = "Century Gothic"` in the ggplot2 theme. This system font is not
available in the PostScript font database on check servers, which causes a hard
error (not merely a warning) during example rendering. The examples are
syntactically correct and functional on systems where the font is installed.

### R CMD check results

0 errors | 0 warnings | 0 notes on:

* macOS, R 4.6.1, `devtools::check(cran = TRUE)`
* win-builder, R-devel (2026-12-12 r91071 ucrt): Status OK
* R-hub (Fedora 44, R-devel 2026-12-12/13): linux, atlas (ATLAS BLAS), mkl (MKL BLAS):
  Status OK on all three. BLIS itself is not available on R-hub; ATLAS and MKL were
  used as alternative BLAS.

### Reverse dependencies

There are no reverse dependencies.
