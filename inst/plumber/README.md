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

Set `GEMINI_API_KEY` to enable LLM-backed modules (provider
`google_gemini`). Optional: `METACHECK_LLM_MODEL` (default
`google_gemini/gemini-3.1-flash-lite-preview`) and `METACHECK_LLM_MAX_CALLS`
(default 200). Without the key, LLM modules fall back to non-LLM behavior.

## Comparing preregistrations (reg_check)

The module `reg_check` needs a RegCheck server. Without one it returns the
traffic light "fail". It is not one of the default modules. To start the
RegCheck server that comes with metacheck next to the API, using models in
Ollama on the same computer:

```bash
REGCHECK_BASE_URL=http://regcheck:8000 OLLAMA_MODEL=gpt-oss:20b \
  docker compose --profile regcheck up
```

| Variable | Meaning |
|---|---|
| `REGCHECK_BASE_URL` | address of the RegCheck server that the API uses |
| `REGCHECK_OLLAMA_URL` | address of Ollama (default `http://host.docker.internal:11434`) |
| `OLLAMA_MODEL`, `OLLAMA_EMBEDDING_MODEL` | the language model (default `llama3.2`) and the embedding model (default `nomic-embed-text-v2-moe`) |
| `OLLAMA_API_KEY` | key for the address of the language model, if it asks for one |
| `OLLAMA_EMBEDDING_BASE_URL` | address of another Ollama for the embedding model |

On Linux, Ollama must also listen on Docker's address, not only on `127.0.0.1`.
A comparison takes from one to several minutes per preregistration, and the API
answers no other request in that time.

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
