# DEWEY
Local R-based RAG tool that verifies claims against Zotero PDFs, enforces strict citations, and queries Crossref for missing papers.
# Dewey — Local Zotero PDF Claim Checker

**Dewey** is a zero-budget R script for auditing scientific claims against your local Zotero PDF library using hybrid retrieval (`ragnar` + DuckDB) and a local Ollama chat model, with a Crossref fallback for candidates outside your vault.

## Features

- **Local Zotero ingestion:** Snapshots `zotero.sqlite` read-only so Zotero can stay open; supports both stored and linked PDFs.
- **Hybrid search store:** Extracts PDF text with `pdftools` and builds a local DuckDB index via `ragnar` (embeddings + BM25).
- **Strict claim auditing:** Evaluates claims as `SUPPORTED`, `PARTIAL`, `CONTRADICTED`, or `NOT FOUND`, quoting excerpts and flagging unsupported spans with `(citation needed)`.
- **No-evidence guardrails:** Enforces a hard bound against inventing citations when excerpts do not directly support a claim.
- **External discovery:** Queries the Crossref API for real DOIs not already in your library (always vet before citing).
- **Saved reports:** Writes timestamped plain-text reports to `claim_checks/`.

## Requirements

- **R 4.6+** (tested in Positron)
- **Ollama** running locally (`ollama serve`), with:
  - Embedding model (default: `nomic-embed-text`)
  - Chat model (default: `qwen3.8:27b`)
- **R packages:** `DBI`, `RSQLite`, `dplyr`, `tidyr`, `stringr`, `glue`, `duckdb`, `ragnar`, `pdftools`, `httr2`, `tibble` (missing packages are installed automatically on first run).

## Quick Start

1. Pull the Ollama models:
   ```bash
   ollama pull nomic-embed-text
   ollama pull qwen3.8:27b
   ```
2. Configure paths (choose one):
   - Set environment variables (`DEWEY_ZOTERO_DB`, `DEWEY_LINKED_DIR`, `DEWEY_MAILTO`, etc.), or
   - Create a local `config.R` (ignored by git) overriding the Section 0 variables.
3. Add your claims to `claims <- c(...)` in `dewy.R` and run the script.

## Suggested `.gitignore`

```gitignore
*.duckdb
*.duckdb.*
*.rds
claim_checks/
config.R
.Rhistory
.RData
.Rproj.user/
```

## Notes & Limitations

- Scanned PDFs without a text layer are skipped and logged for OCR.
- Crossref results are keyword matches outside your library—verify abstracts, methods, and DOIs manually before citing.
