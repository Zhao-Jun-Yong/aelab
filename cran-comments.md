## Update: v1.2.0

This updates the CRAN version 1.1.3. The main changes are in the greenhouse gas
flux functions; NEWS.md lists all of them, including changed defaults in
`calculate_regression()`.

### Notes on `\dontrun` in examples

Plot function examples (`plot_point`, `plot_line`, `plot_box`, `plot_bar`,
and related scale/palette functions) are wrapped in `\dontrun{}` because they
set `family = "Century Gothic"` in the ggplot2 theme. This system font is not
available in the PostScript font database on check servers, which causes a hard
error (not merely a warning) during example rendering. The examples are
syntactically correct and functional on systems where the font is installed.

### R CMD check results

0 errors | 0 warnings | 1 note (macOS, R 4.6.1, `--as-cran`)

* NOTE: HTML validation was skipped because the local 'tidy' is too old; not a
  package issue.

The package was also checked with `TZ=UTC`: 0 errors | 0 warnings | 0 notes.

### Reverse dependencies

There are no reverse dependencies.
