# ==============================================================================
# Dewey — Zotero PDF Claim Checker  (R 4.6+ / Positron / Ollama, $0 budget)
# 1. Reads a local Zotero library and its PDFs (stored or linked)
# 2. Builds a searchable local store (embeddings + BM25) in DuckDB via ragnar
# 3. Checks claims against your PDFs with a local Ollama chat model
# 4. Rewrites claims using in-text citations from your library only
# 5. Queries Crossref for real DOIs outside your library when needed
# ==============================================================================

# ------------------------------------------------------------------------------
# 0. SETTINGS  (override via environment variables or an untracked config.R)
# ------------------------------------------------------------------------------
if (file.exists("config.R")) source("config.R")

env_or <- function(var, default) {
  val <- Sys.getenv(var, unset = "")
  if (nzchar(val)) val else default
}

LINKED_BASE_DIR <- env_or("DEWEY_LINKED_DIR", file.path(Sys.getenv("USERPROFILE", "~"), "Zotero", "linked"))
ZOTERO_DB       <- env_or("DEWEY_ZOTERO_DB",  file.path(Sys.getenv("USERPROFILE", "~"), "Zotero", "zotero.sqlite"))
STORE_PATH      <- env_or("DEWEY_STORE_PATH", "zotero_lit.ragnar.duckdb")
ZLIB_PATH       <- env_or("DEWEY_ZLIB_PATH",  "z_lib.rds")
REPORT_DIR      <- env_or("DEWEY_REPORT_DIR", "claim_checks")
BOT_NAME        <- env_or("DEWEY_BOT_NAME",   "Dewey")
EMBED_MODEL     <- env_or("DEWEY_EMBED_MODEL","nomic-embed-text")
CHAT_MODEL      <- env_or("DEWEY_CHAT_MODEL", "qwen3.8:27b")
OLLAMA_URL      <- env_or("DEWEY_OLLAMA_URL", "http://localhost:11434")
NUM_CTX         <- as.integer(env_or("DEWEY_NUM_CTX", "16384"))
THINK           <- as.logical(env_or("DEWEY_THINK", "TRUE"))
TOP_K           <- as.integer(env_or("DEWEY_TOP_K", "8"))

REBUILD_STORE   <- FALSE   # TRUE = re-read all PDFs (do this after adding papers)
TEST_SUBSET     <- NULL    # e.g. 5 to test-build on 5 papers; NULL = whole library
DOMAIN_FOCUS    <- "deep-sea microbial and fungal ecology"

MAILTO          <- env_or("DEWEY_MAILTO", "user@example.com") # Crossref polite pool

# ------------------------------------------------------------------------------
# 1. Packages
# ------------------------------------------------------------------------------
needed <- c(
  "DBI", "RSQLite", "dplyr", "tidyr", "stringr", "glue",
  "duckdb", "ragnar", "pdftools", "httr2", "tibble"
)
missing_pkgs <- needed[!needed %in% rownames(installed.packages())]
if (length(missing_pkgs) > 0) {
  options(timeout = 300)
  install.packages(missing_pkgs)
}
suppressPackageStartupMessages({
  library(DBI); library(RSQLite); library(dplyr); library(tidyr)
  library(stringr); library(glue); library(duckdb); library(ragnar)
  library(pdftools); library(httr2); library(tibble)
})

# ------------------------------------------------------------------------------
# 2. Helpers
# ------------------------------------------------------------------------------
first_or_na <- function(x) if (length(x) > 0 && !is.null(x[[1]])) x[[1]] else NA

close_store <- function(s) {
  try(DBI::dbDisconnect(s@con, shutdown = TRUE), silent = TRUE)
  invisible(gc())
}

check_ollama <- function() {
  ok <- tryCatch({
    tags <- httr2::request(paste0(OLLAMA_URL, "/api/tags")) |>
      httr2::req_timeout(10) |>
      httr2::req_perform() |>
      httr2::resp_body_json()
    have <- vapply(tags$models, function(m) m$name, character(1))
    for (m in c(CHAT_MODEL, EMBED_MODEL)) {
      if (!any(startsWith(have, m))) {
        warning(glue("Ollama model '{m}' not found. Run: ollama pull {m}"), call. = FALSE)
      }
    }
    TRUE
  }, error = function(e) FALSE)

  if (!ok) {
    stop("Ollama isn't running. Open the Ollama app (or run `ollama serve`) and try again.",
         call. = FALSE)
  }
}

# ------------------------------------------------------------------------------
# 3. Read Zotero metadata and find local PDF paths
# ------------------------------------------------------------------------------
get_zotero_library <- function(zotero_db = ZOTERO_DB, linked_base = LINKED_BASE_DIR) {
  snap_path <- file.path(tempdir(), "zotero_snapshot.sqlite")
  ok <- file.copy(zotero_db, snap_path, overwrite = TRUE)
  stopifnot(ok, file.exists(snap_path))

  con <- DBI::dbConnect(RSQLite::SQLite(), snap_path, flags = RSQLite::SQLITE_RO)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  fields <- DBI::dbGetQuery(con, "
    SELECT id.itemID, f.fieldName, idv.value
    FROM itemData id
    JOIN fields f           ON id.fieldID = f.fieldID
    JOIN itemDataValues idv ON id.valueID = idv.valueID
    WHERE f.fieldName IN ('title', 'date', 'DOI')
  ")

  creators <- DBI::dbGetQuery(con, "
    SELECT ic.itemID, c.lastName
    FROM itemCreators ic
    JOIN creators c ON ic.creatorID = c.creatorID
    WHERE ic.orderIndex = 0
  ")

  attachments <- DBI::dbGetQuery(con, "
    SELECT ia.itemID AS att_itemID, ia.parentItemID AS itemID,
           ia.path AS att_path, ia.linkMode, i.key AS att_key
    FROM itemAttachments ia
    JOIN items i ON ia.itemID = i.itemID
    WHERE ia.parentItemID IS NOT NULL
      AND (ia.contentType = 'application/pdf' OR lower(ia.path) LIKE '%.pdf')
  ")

  meta <- fields |>
    tidyr::pivot_wider(names_from = fieldName, values_from = value,
                       values_fn = dplyr::first)
  for (col in c("title", "date", "DOI")) {
    if (!col %in% names(meta)) meta[[col]] <- NA_character_
  }

  meta <- meta |>
    dplyr::left_join(creators, by = "itemID") |>
    dplyr::mutate(
      year     = stringr::str_extract(dplyr::coalesce(date, ""), "\\b(19|20)\\d{2}\\b"),
      author   = dplyr::coalesce(lastName, "Unknown"),
      cite_key = dplyr::if_else(!is.na(year), paste0(author, " (", year, ")"), author)
    )

  storage_root <- file.path(dirname(zotero_db), "storage")

  out <- attachments |>
    dplyr::mutate(
      att_path = dplyr::coalesce(att_path, ""),
      pdf_path = dplyr::case_when(
        startsWith(att_path, "storage:") ~
          file.path(storage_root, att_key, sub("^storage:", "", att_path)),
        startsWith(att_path, "attachments:") & nzchar(linked_base) ~
          file.path(linked_base, sub("^attachments:", "", att_path)),
        nzchar(att_path) ~ att_path,
        TRUE ~ NA_character_
      ),
      pdf_path = normalizePath(pdf_path, winslash = "/", mustWork = FALSE),
      exists   = !is.na(pdf_path) & file.exists(pdf_path),
      stored   = linkMode %in% c(0L, 1L)
    )

  broken <- out |> dplyr::filter(!exists, nzchar(att_path))
  if (nrow(broken) > 0) {
    message(nrow(broken), " PDF attachment(s) point to files that don't exist (moved or renamed).")
  }

  out |>
    dplyr::filter(exists) |>
    dplyr::arrange(itemID, dplyr::desc(stored)) |>
    dplyr::distinct(itemID, .keep_all = TRUE) |>
    dplyr::left_join(meta, by = "itemID") |>
    dplyr::select(itemID, cite_key, title, doi = DOI, pdf_path)
}

# ------------------------------------------------------------------------------
# 4. Build the local store (embeddings + BM25 in DuckDB)
# ------------------------------------------------------------------------------
build_local_pdf_store <- function(z_lib, store_path = STORE_PATH,
                                  embed_model = EMBED_MODEL) {
  store <- ragnar::ragnar_store_create(
    location  = store_path,
    embed     = function(x) ragnar::embed_ollama(x, model = embed_model),
    overwrite = TRUE
  )

  skipped <- character(0)
  for (i in seq_len(nrow(z_lib))) {
    row      <- z_lib[i, ]
    pdf_file <- row$pdf_path

    pages <- tryCatch(pdftools::pdf_text(pdf_file), error = function(e) NULL)
    full_txt <- if (is.null(pages)) "" else paste(pages, collapse = "\n\n")
    if (!nzchar(trimws(full_txt))) {
      skipped <- c(skipped, row$cite_key)
      next
    }

    doi_val <- row$doi
    if (is.na(doi_val) || !nzchar(trimws(doi_val))) {
      first_two <- paste(pages[seq_len(min(2L, length(pages)))], collapse = "\n")
      doi_val <- stringr::str_extract(first_two, "10\\.\\d{4,9}/[-._;()/:A-Za-z0-9]+")
    }
    doi_label <- if (is.na(doi_val) || !nzchar(doi_val)) "NO_DOI_FOUND" else doi_val

    header <- glue("CITATION: {row$cite_key} | DOI: {doi_label} | FILE: {basename(pdf_file)}\n\n")
    doc    <- ragnar::MarkdownDocument(text = paste0(header, full_txt), origin = pdf_file)

    res <- tryCatch({
      ragnar::ragnar_store_insert(store, ragnar::markdown_chunk(doc))
      TRUE
    }, error = function(e) {
      message("  ! failed: ", row$cite_key, " -> ", conditionMessage(e))
      FALSE
    })

    if (res) message(sprintf("[%d/%d] %s", i, nrow(z_lib), row$cite_key))
    else skipped <- c(skipped, row$cite_key)
  }

  message("Building index...")
  ragnar::ragnar_store_build_index(store)

  if (length(skipped) > 0) {
    message("\nSkipped (no text layer or error). These need OCR to be searchable:")
    message(paste(" -", skipped, collapse = "\n"))
  }
  store
}

# ------------------------------------------------------------------------------
# 5. Ollama chat (native API)
# ------------------------------------------------------------------------------
ollama_chat <- function(system_prompt, user_prompt) {
  body <- list(
    model    = CHAT_MODEL,
    stream   = FALSE,
    think    = THINK,
    options  = list(num_ctx = NUM_CTX, temperature = 0.2),
    messages = list(
      list(role = "system", content = system_prompt),
      list(role = "user",   content = user_prompt)
    )
  )
  resp <- httr2::request(paste0(OLLAMA_URL, "/api/chat")) |>
    httr2::req_body_json(body) |>
    httr2::req_timeout(3600) |>
    httr2::req_perform()
  out <- httr2::resp_body_json(resp)$message$content
  trimws(gsub("(?s)<think>.*?</think>", "", out, perl = TRUE))
}

# ------------------------------------------------------------------------------
# 6. Crossref lookup: real DOIs for papers NOT in your library
# ------------------------------------------------------------------------------
lookup_crossref <- function(query, rows = 6) {
  res <- tryCatch({
    httr2::request("https://api.crossref.org/works") |>
      httr2::req_url_query(
        query.bibliographic = substr(query, 1, 300),
        rows   = rows,
        filter = "type:journal-article",
        select = "DOI,title,author,issued,container-title",
        mailto = MAILTO
      ) |>
      httr2::req_timeout(30) |>
      httr2::req_perform() |>
      httr2::resp_body_json()
  }, error = function(e) NULL)

  items <- res$message$items
  if (is.null(items) || length(items) == 0) return(tibble::tibble())

  dplyr::bind_rows(lapply(items, function(it) {
    tibble::tibble(
      first_author = if (length(it$author)) (it$author[[1]]$family %||% NA_character_) else NA_character_,
      year    = as.character(first_or_na(it$issued$`date-parts`[[1]])),
      title   = as.character(first_or_na(it$title)),
      journal = as.character(first_or_na(it$`container-title`)),
      doi     = it$DOI %||% NA_character_
    )
  }))
}

# ------------------------------------------------------------------------------
# 7. Claim checker
# ------------------------------------------------------------------------------
checker_prompt <- glue::glue("
You are {BOT_NAME}, a strict citation checker for a scientific literature review on {DOMAIN_FOCUS}.
You receive a CLAIM and numbered EXCERPTS from the author's own PDF library.
Each excerpt is labelled with a citation like 'Smith (2020)'.

Rules:
- Use ONLY the provided excerpts. Never invent authors, years, findings, or DOIs.
- Cite in-text as (Author, Year), taken from the excerpt labels.
- An excerpt only SUPPORTS a statement if it says the same thing, not just the same topic or adjacent taxa/ecosystems.
- HARD BOUND: If zero excerpts directly support the claim, you MUST output VERDICT: NOT FOUND,
  write 'None' under EVIDENCE, provide 2-5 concise Crossref search terms under QUERY, and do NOT
  fabricate a REVISED CLAIM.
- If part of the claim has no support in the excerpts, mark that part (citation needed).
- Keep the author's voice and wording where possible; change only what the evidence requires.

Reply in exactly this format:

VERDICT: SUPPORTED | PARTIAL | CONTRADICTED | NOT FOUND

EVIDENCE:
- [number] Author (Year): \"exact quoted sentence from the excerpt\" -> what it supports (or None)

PROBLEMS:
- anything overstated, wrong, or unsupported (or 'None')

QUERY:
- search keywords if NOT FOUND or PARTIAL (or 'None')

REVISED CLAIM:
the claim rewritten with in-text citations, unsupported parts marked (citation needed) (or 'N/A — query external sources')
")

check_claim <- function(claim, store, z_lib, top_k = TOP_K, max_chars = 1500) {
  message("\n", BOT_NAME, " is checking: ", substr(claim, 1, 80), "...")
  hits <- ragnar::ragnar_retrieve(store, text = claim, top_k = top_k) |>
    dplyr::left_join(dplyr::select(z_lib, origin = pdf_path, cite_key, lib_doi = doi),
                     by = "origin") |>
    dplyr::mutate(cite_key = dplyr::coalesce(cite_key, basename(origin)))

  excerpts <- if (nrow(hits) == 0) {
    "[NONE]"
  } else {
    paste0("[", seq_len(nrow(hits)), "] ", hits$cite_key, "\n",
           substr(hits$text, 1, max_chars), collapse = "\n\n---\n\n")
  }

  verdict <- ollama_chat(
    checker_prompt,
    paste0("CLAIM:\n", claim, "\n\nEXCERPTS:\n", excerpts)
  )

  lib_dois <- tolower(stats::na.omit(z_lib$doi))
  outside  <- lookup_crossref(claim)
  if (nrow(outside) > 0) {
    outside <- dplyr::filter(outside, !tolower(doi) %in% lib_dois)
  }

  sources <- dplyr::distinct(hits, cite_key, lib_doi)

  report <- c(
    paste0("======= ", toupper(BOT_NAME), " CITATION REPORT ======="), "",
    "================ CLAIM ================", claim, "",
    "=============== RESULT ================", verdict, "",
    "========= LIBRARY SOURCES SEARCHED =========",
    if (nrow(sources) > 0) {
      paste0("- ", sources$cite_key, "  DOI: ", dplyr::coalesce(sources$lib_doi, "none"))
    } else {
      "None retrieved."
    }, "",
    "=== CANDIDATES NOT IN YOUR LIBRARY (Crossref keyword match; vet before citing) ===",
    if (nrow(outside) > 0) {
      paste0("- ", outside$first_author, " (", outside$year, "). ", outside$title,
             ". ", outside$journal, ". https://doi.org/", outside$doi)
    } else {
      "None found."
    }
  )

  cat(report, sep = "\n")
  dir.create(REPORT_DIR, showWarnings = FALSE, recursive = TRUE)
  out_file <- file.path(REPORT_DIR, paste0("check_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".txt"))
  writeLines(report, out_file)
  message("\nSaved: ", normalizePath(out_file))

  invisible(list(claim = claim, verdict = verdict, evidence = hits, outside = outside))
}

# ------------------------------------------------------------------------------
# 8. RUN
# ------------------------------------------------------------------------------
message("Hi, I'm ", BOT_NAME, ". Loading your library...")
check_ollama()

if (exists("store")) { close_store(store); rm(store) }

if (REBUILD_STORE || !file.exists(STORE_PATH) || !file.exists(ZLIB_PATH)) {
  z_lib <- get_zotero_library()
  message(nrow(z_lib), " PDFs found in Zotero.")
  if (nrow(z_lib) == 0) stop("No PDFs found. Check ZOTERO_DB path.", call. = FALSE)
  if (!is.null(TEST_SUBSET)) z_lib <- head(z_lib, TEST_SUBSET)
  saveRDS(z_lib, ZLIB_PATH)
  build_store <- build_local_pdf_store(z_lib)
  close_store(build_store); rm(build_store)
} else {
  z_lib <- readRDS(ZLIB_PATH)
  message("Using existing store (", nrow(z_lib), " PDFs). Set REBUILD_STORE <- TRUE to refresh.")
}

store <- ragnar::ragnar_store_connect(STORE_PATH, read_only = TRUE)

# ---- Put your claims here (one or many) ----
claims <- c(
  "Example claim to verify against your local Zotero PDFs."
)

results <- lapply(claims, check_claim, store = store, z_lib = z_lib)