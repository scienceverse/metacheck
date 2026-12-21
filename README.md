# metacheck

<!-- badges: start -->
[![DOI](https://zenodo.org/badge/926991536.svg)](https://doi.org/10.5281/zenodo.20704754)

![Made in Europe](https://img.shields.io/badge/Made_in_Europe-003399?logo=european-union&logoColor=FFCC00)

[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)

[![Codecov test coverage](https://codecov.io/gh/scienceverse/metacheck/graph/badge.svg)](https://app.codecov.io/gh/scienceverse/metacheck)
<!-- badges: end -->

The goal of metacheck is to automatically check research outputs for best practices. You can find out more at <https://www.scienceverse.org/metacheck/>.

## Installation

You can install the development version of metacheck from [GitHub](https://github.com/) with:

``` r
pak::pkg_install("scienceverse/metacheck")
```

## Run a check with a local model

Start [Ollama](https://ollama.com/) and run `ollama pull qwen3.5:2b` in a
terminal once. No cloud key is needed. This example tests connectivity.
In a small Python client experiment using both schema variants, the 2B
model made errors on all five synthetic passages containing power analyses.
Check every value against the paper, including rows marked complete. See
the [module review](tests/MODULE_REVIEW.md) for scope and examples.

```r
library(metacheck)
llm_model("ollama/qwen3.5:2b")
llm_reasoning("none")
llm_use(TRUE)
result <- module_run(demopaper(), "power")
llm_use(FALSE)
result$table
```

On versions with per-check model control, you can leave `llm_use(FALSE)`
in place and run `module_run(demopaper(), "power", llm = TRUE)`.

The default Ollama address is `http://localhost:11434`. See `?llm` for direct
queries and the [Plumber instructions](inst/plumber/README.md#llm-configuration)
for server configuration.

## Notes for Developers

You may not contribute any code unless you also contribute a test of this code.

Check tests/testthat/helper.R for custom test skip functions. All tests requiring a web connection, LLM, or long tests should be skipped or mocked. You can control this globally with the skip functions in this file (e.g., comment out the first `skip()` function in each custom function to run all tests of this type unless on cran/covr).
