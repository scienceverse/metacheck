# Plumber API Structure

This directory contains the Plumber API for the metacheck package.

The API wraps metacheck functionality to provide endpoints that can be accessed via HTTP requests, accepting bibr JSON files and mostly optional parameters.

This enables the use metacheck as a web service, as part of various pipelines, with other services, or a with a frontend.

## Running the API

### Using the prebuilt Docker Image
```bash
docker run -p 2005:2005 scienceverse/metacheck:latest
```

### From R

```r
# install.packages(c("plumber", "logger"), repos = "https://cloud.r-project.org/") # getting the necessary packages to run the API
library(plumber)
pr <- plumb("inst/plumber/api.R")
pr$run(host = "0.0.0.0", port = 2005)
```

### Using Docker Compose

```bash
cd inst/plumber
docker compose up --build
```


## Directory Structure

```
inst/plumber/
├── api.R                    # Main API entry point
├── run_api.R                # R script to run the API
├── run_api.sh               # Shell script to run the API
├── docker-compose.yml       # Docker Compose configuration
├── Dockerfile               # Docker image definition
├── endpoints/               # API endpoint definitions
│   ├── paper.R             # Paper analysis endpoints
└── utils/                   # Shared utility functions
    ├── validators.R        # Validation functions
    └── helpers.R           # Helper functions
```

## API Endpoints

### Paper Analysis (`/paper/*`)

All `POST` endpoints accept **uploaded bibr JSON files** for analysis:

- `GET  /paper/modules` - List the metacheck modules this API can run (no upload)
- `POST /paper/info` - Extract paper information (title, keywords, DOI, etc.)
- `POST /paper/authors` - Get author table
- `POST /paper/references` - Get bibliography/references
- `POST /paper/cross-references` - Get in-text citation cross-references
- `POST /paper/search` - Search text within the paper (requires `pattern` parameter)
- `POST /paper/module` - Run a specific metacheck module on the paper (requires `name` parameter)
- `POST /paper/check` - Get all metadata + run all/select metacheck modules on the paper (optional `modules` and `report` parameters)


## Key Features

### bibr JSON Input

Paper analysis endpoints accept **bibr JSON files** — the output of the
[bibr](https://github.com/scienceverse/bibr) extraction pipeline
(`POST /papers/extract`). They are read with metacheck's internal bibr
reader. GROBID XML is no longer accepted by the API (the metacheck R package
still reads it via `read()`).

### JSON Response Format (D79)

All endpoints emit **plain, unboxed, full-precision JSON** (matching pytacheck):

- Scalar fields are unboxed (`"status": "ok"`, `"count": 28`, `"report_html": "..."`), never one-element arrays.
- Numbers keep full precision (`digits = NA`) rather than rounding to 4 decimal places.
- Missing and non-finite numeric values (`NA`, `NaN`, `Inf`, `-Inf`) serialize as JSON `null`, and every data-frame column is retained in every row object.
- `NULL` serializes as `null` (not `{}`), absent paper tables (`authors`, `references`, `cross_references`) serialize as `[]`, and array/list-column fields (`modules`, `modules_run`, `keywords`) stay JSON arrays regardless of length.

### Module Support

Shadows the available metacheck modules as API endpoints.
The `/paper/module` endpoint allows you to run any metacheck module dynamically. Available modules are automatically detected from the package installation, and `GET /paper/modules` returns that list (the same names `/module` and `/check` validate against).
You can also use the `/paper/check` endpoint to run several modules at once. When `modules` is omitted, it runs the default modules of metacheck's `report()`; name modules in `modules` (comma-separated) to run others, such as `author_check` or `tortured_phrases`, or use `modules=all` to run every module.

By default `/paper/check` also renders metacheck's native HTML report (via Quarto) and returns it as `report_html`. This is the most expensive part of the call; pass `report=false` to skip the render and get the JSON results only.

## LLM configuration

To enable a local model, start Ollama, download a model once and set the
model name before starting Plumber. No cloud API key is needed. The 2B
example tests connectivity. Check extracted fields against the paper
before relying on a model-generated result.

```sh
ollama pull qwen3.5:2b
export METACHECK_LLM_MODEL=ollama/qwen3.5:2b
Rscript run_api.R
```

Use these settings in the server environment. A base URL alone leaves LLM
use off. An explicit model takes precedence over the Gemini default, even
if the selected server is unavailable.

| Model prefix | Server setting | Default |
| --- | --- | --- |
| `ollama/` | `OLLAMA_BASE_URL` | `http://localhost:11434` |
| `lmstudio/` | `LMSTUDIO_BASE_URL` | `http://localhost:1234` |
| `vllm/` | `VLLM_BASE_URL` including `/v1` | Set this or the R option `metacheck.llm.vllm.base_url` |

For Docker, use an address reachable from the API container. Loopback
refers to the container itself. Only use a server you trust with paper text
and repository data. A provider prefix does not constrain the server address.
Restart the process after changing settings. Removing the model variable in
an active session can leave the earlier model enabled. Check the full model
name even when a Gemini key is present.

For Gemini, set `GEMINI_API_KEY`. Its default model is
`google_gemini/gemini-3.1-flash-lite-preview`. All providers use
`METACHECK_LLM_MAX_CALLS` (default 200) per call to `llm()`. Use a positive
integer. Zero can leave an earlier limit in effect. For comparisons, use
separate caches per model build or disable the response cache. See the
[module review](../../tests/MODULE_REVIEW.md) before interpreting results.

## Example Usage

### List Available Modules

```bash
curl http://localhost:2005/paper/modules
```

### Analyze a bibr JSON File

```bash
curl -X POST http://localhost:2005/paper/info \
  -F "file=@paper.json" \
  -F "fields=title,doi,keywords"
```

### Get Authors from JSON

```bash
curl -X POST http://localhost:2005/paper/authors \
  -F "file=@paper.json"
```

### Search Paper Text

```bash
curl -X POST http://localhost:2005/paper/search \
  -F "file=@paper.json" \
  -F "pattern=statistics"
```

### Run a Module

```bash
curl -X POST http://localhost:2005/paper/module \
  -F "file=@paper.json" \
  -F "name=ref_replication"
```

### Run Multiple Checking Modules

```bash
# Run all available modules
curl -X POST http://localhost:2005/paper/check \
  -F "file=@paper.json"

# Run specific modules
curl -X POST http://localhost:2005/paper/check \
  -F "file=@paper.json" \
  -F "modules=stat_p_exact,stat_check"

# Skip the (expensive) HTML report render — JSON results only
curl -X POST http://localhost:2005/paper/check \
  -F "file=@paper.json" \
  -F "report=false"
```


## Files

### `api.R`

Main entry point that mounts endpoint groups.

### `endpoints/paper.R`

Paper analysis endpoints - handles bibr JSON file uploads, reads papers via `read_paper()`, and runs metacheck functions/modules.
