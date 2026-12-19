# mod readme

info for 2026 fluctuating growth/survival modeling expts.

## field seasons and expts

| field season | expt | notes |
|------------------------|------------------------|------------------------|
| 2026 summer | dev, tdt | modeling expts (larval development + survival at 40C) |

## expt details

see gsheet for details, but in brief:

-   start at 2x2 (max vs fluct, 4hr soaks),
    -   exptal: transfer to 40C at 3rd (exptal bugs)
        -   measure: time to death, mass at 24h and 48h after transfer (not that rigorous tho)
    -   ctrl: or keep at trt through eclosion (but note some wonkiness w the transfers)
-   identify bugs via `jdate.transfer` (instead of `trt.type`): ctrl bugs are `NA`

other data sources (see `data/`):

-   Ty/Ef's "delayed exposure" data (may or may not exist?)

-   WV's 395 data (see email for compilation but also in `import/`)

## workflow details

from `scripts/`:

1.  `import.Rmd`: export raw gsheets to `data/gsheets-import.csv`
2.  `clean.Rmd`: clean gsheet exports for further tidying (just a super rough pass at column formatting, mostly)
    1.  exports to `data/raw/` (all the columns + notes) and `data/clean/` (just columns for tidying)
3.  `tidy.Rmd`: creates the dev binaries, etc, for wrangling. purl to the `R/tidy.R` version for use in `analysis-*.Rmd` scripts
4.  `analysis-*.Rmd`: analysis scripts
    1.  depends on `*_utils.R` scripts (utility functions); `wrangle.R` (wrangle functions)

exports in `figs/` or elsewhere
