## lwplot

[![CI](https://github.com/eddelbuettel/lwplot/workflows/ci/badge.svg)](https://github.com/eddelbuettel/lwplot/actions?query=workflow%3Aci)
[![License](https://img.shields.io/badge/license-GPL%20%28%3E=%202%29-brightgreen.svg?style=flat)](https://www.r-project.org/Licenses/GPL-2) 
[![r-universe](https://eddelbuettel.r-universe.dev/badges/lwplot)](https://eddelbuettel.r-universe.dev/lwplot)
[![Coverage](https://codecov.io/github/eddelbuettel/lwplot/graph/badge.svg?token=3Y2L248303)](https://codecov.io/github/eddelbuettel/lwplot)
[![Last Commit](https://img.shields.io/github/last-commit/eddelbuettel/lwplot)](https://github.com/eddelbuettel/lwplot)

This is an *experimental* fork of [ggplot2](README-ggplot2.md) which explores if we 
can make it part of the [tinyverse](http://www.tinyverse.org).

### What's with the name?

LW can stand for _lighter-weight_ but also for Leland Wilkinson of _Grammar of Graphics_ fame.

### Which Version ?

We started off ggplot2 2.1.0 which still had somewhat moderate dependencies:

```
Depends: R (>= 3.1)
Imports: digest, grid, gtable (>= 0.1.1), MASS, plyr (>= 1.7.1),
        reshape2, scales (>= 0.3.0), stats
```

Version 2.2.0 of ggplot2 introduced the `tibble` and `lazyeval`:

```
Depends: R (>= 3.1)
Imports: digest, grid, gtable (>= 0.1.1), MASS, plyr (>= 1.7.1),
        reshape2, scales (>= 0.4.1), stats, tibble, lazyeval
```

Version 3.0.0 of ggplot2 adds `rlang`, `mgcv`, `viridisLite`, `withr`:

```
Depends: R (>= 3.1)
Imports: digest, grid, gtable (>= 0.1.1), lazyeval, MASS, mgcv, plyr
        (>= 1.7.1), reshape2, rlang, scales (>= 0.5.0), stats, tibble,
        viridisLite, withr (>= 2.0.0)
```

### Status

Excellent, glad you asked. 

After some minimal initial changes, it passed `R CMD check` as `lwplot`.  And
following some initial work, `reshape2` was gone. Years later, and with
much-appreciated agentic assistance, we have removed `scales`, `gtables`,
`digest`, moved `MASS` to Suggests:, and, finally, `plyr` and `data.table`
have also been removed, with its uses replaced by base R helpers. Use of
`testthat` has been replaced by `tinytest`.

The package now only depends on base R.  This work was made possible thanks
to the assistance of both deepseek-v4.1-flash, inkling-2-mini, and kiwi-k3.1.

So now we are at

```
Depends: R (>= 3.1)
Imports: grid, stats, tools
```

To be clear, removing all dependencies was done in part to see if it could in
fact be done. Keeping selected dependencies may well keep the code easier to
maintain and more performant. But this was a useful experiment.

And of course it still passes all tests, and renders _e.g._ all the plots in
[Getting Started with R](https://github.com/eddelbuettel/gsir-te).

Version 0.0.4 of lwplot adds support for the newer ggplot2 theme format, and
allows concurrent load or use (not that we envision that, but it also avoids
'method overwrites' warnings on load).

We have enabled test coverage reporting, and have raised test coverage from
the initial level of just 63.1% of lines of code to (currently) 92.5% of
lines, more than trippling the number of tests from 712 (in ggplot2 2.1.0) to
now 2229 test assertions.

### Who

Dirk Eddelbuettel for this repo.

Hadley Wickham and many collaborators for the underlying ggplot2 2.1.0.

Open-weight models deepseek-v4.1-flash, inkling-2-mini, kiwi-k3.1, and
qwen4-35b-a3b for the (somewhat experimental) patches replacing the remaining
dependencies to arrive at a 'base R'-only steady state.

### License

GPL-2 as before

### Anything else

Please don't distribute this yet. It's still experimental. Consider
[tinyplot](https://github.com/grantmcdermott/tinyplot) as a well crafted _and
tiny_ alternative plotting engine.
