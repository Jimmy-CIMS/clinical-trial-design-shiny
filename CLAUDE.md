# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Commands

**Run the app:**
```r
shiny::runApp()          # from R console in project root
Rscript -e "shiny::runApp()"  # from shell
```

**Run tests:**
```r
testthat::test_dir("tests/testthat")
# Run a single test file:
testthat::test_file("tests/testthat/test-utils.R")
```

**Install dependencies:**
```r
install.packages(c("shiny", "bslib", "DT", "scales"))
# Or from DESCRIPTION:
pak::pak()   # if pak is available
```

## Architecture

The app uses a **three-module Shiny structure** with `bslib` for layout (no Shiny modules package — raw `NS()`/`moduleServer()`).

```
app.R                      # page_navbar shell; sources all R/ files; wires modules
R/
  utils.R                  # Pure R stat functions (no Shiny) — testable in isolation
  mod_sample_size.R        # Sample size & power tab
  mod_randomization.R      # Block randomization schedule tab
  mod_design_viz.R         # Trial schema & timeline visualization tab
www/custom.css             # Minor bslib overrides
tests/testthat/
  test-utils.R             # Unit tests for utils.R functions only
```

### Key design decisions

- **`utils.R` is pure R** — all statistical calculations (`n_two_prop`, `power_two_prop`, `n_two_mean`, `power_two_mean`, `block_randomize`) live here with no Shiny dependency. This is the only layer covered by unit tests.
- **Modules are self-contained** — each `mod_*.R` exports a `_ui` / `_server` pair. No cross-module reactive sharing; `app.R` just invokes them.
- **No `renv`** — dependencies are declared in `DESCRIPTION` only. If adding `renv`, run `renv::init()` and commit `renv.lock`.
- **`DT` is used in the randomization module** — it must be loaded via `library(DT)` if adding more modules that use it, or add it to the `library()` calls in `app.R`.

### Adding a new tab

1. Create `R/mod_<name>.R` with `mod_<name>_ui(id)` and `mod_<name>_server(id)`.
2. Add `source("R/mod_<name>.R")` in `app.R`.
3. Add a `nav_panel(...)` in the `ui` and call `mod_<name>_server(...)` in `server`.
