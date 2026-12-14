################################################################################
# Title: Fetch Federal (laws-lois-xml) and Provincial (BC Laws CiviX XML) Inputs
# Purpose:
#   Acquires and caches authoritative XML legislative texts for all included
#   statutes in data/statute_manifest.csv:
#   - Federal: sparse shallow clone of https://github.com/justicecanada/laws-lois-xml
#   - Provincial: BC Laws CiviX REST XML API (/civix/.../xml)
################################################################################

library(here)
library(data.table)
library(xml2)
library(curl)
library(stringr)

if (!exists("init_pipeline_root", mode = "function")) {
  utils_candidates <- c("R/utils.R", "LAPSE_pipeline/R/utils.R")
  utils_path <- utils_candidates[file.exists(utils_candidates)][1]
  if (is.na(utils_path)) stop("Cannot locate R/utils.R")
  source(utils_path)
}
init_pipeline_root()

#' Fetch or update the federal laws-lois-xml sparse checkout
fetch_federal_xml_repo <- function(repo_dir = here("data", "raw_xml", "federal_repo"),
                                   refresh = FALSE) {
  dir.create(dirname(repo_dir), recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(file.path(repo_dir, ".git"))) {
    cat("Cloning justicecanada/laws-lois-xml (sparse English checkout)...\n")
    status <- system2("git", c(
      "clone", "--depth", "1", "--filter=blob:none", "--sparse",
      "https://github.com/justicecanada/laws-lois-xml.git", shQuote(repo_dir)
    ))
    if (status != 0) stop("git clone failed for laws-lois-xml")
    status2 <- system2("git", c("-C", shQuote(repo_dir), "sparse-checkout", "set", "eng/acts", "eng/regulations"))
    if (status2 != 0) stop("git sparse-checkout failed for laws-lois-xml")
  } else if (isTRUE(refresh)) {
    cat("Updating existing laws-lois-xml checkout...\n")
    status <- system2("git", c("-C", shQuote(repo_dir), "pull", "--ff-only"))
    if (status != 0) warning("git pull returned non-zero status; using existing checkout.")
  } else {
    cat("Using cached federal laws-lois-xml checkout.\n")
  }

  head_sha <- trimws(system2("git", c("-C", shQuote(repo_dir), "rev-parse", "HEAD"), stdout = TRUE)[1])
  head_date <- trimws(system2("git", c("-C", shQuote(repo_dir), "show", "-s", "--format=%ci", "HEAD"), stdout = TRUE)[1])
  list(repo_dir = repo_dir, sha = head_sha, commit_date = head_date)
}

#' Resolve federal XML path from manifest locator (with punctuation fallback)
resolve_federal_xml_path <- function(repo_dir, source_locator, instrument_id) {
  direct <- file.path(repo_dir, source_locator)
  if (file.exists(direct)) return(direct)

  # Fallback: match by normalized alphanumeric stem inside same directory
  sub_dir <- dirname(direct)
  if (dir.exists(sub_dir)) {
    candidates <- list.files(sub_dir, pattern = "\\.xml$", full.names = TRUE)
    norm <- function(x) tolower(gsub("[^a-z0-9]", "", x))
    target <- norm(instrument_id)
    hits <- candidates[norm(tools::file_path_sans_ext(basename(candidates))) == target]
    if (length(hits) >= 1) return(hits[1])
  }
  NA_character_
}

.lapse_use_python_dl <- FALSE

#' Download a single URL to disk (tries libcurl, falls back to Python urllib on Windows corporate SSL stores)
download_xml_file <- function(url, dest_path) {
  dir.create(dirname(dest_path), recursive = TRUE, showWarnings = FALSE)
  ok <- FALSE
  if (!.lapse_use_python_dl) {
    ok <- tryCatch({
      h <- curl::new_handle()
      curl::handle_setheaders(h, "User-Agent" = "LAPSE-Research-Pipeline/1.0 (DFO Pacific Science)")
      curl::curl_download(url, destfile = dest_path, handle = h, quiet = TRUE)
      TRUE
    }, error = function(e) {
      if (grepl("SEC_E_UNTRUSTED_ROOT|SSL peer certificate", e$message, ignore.case = TRUE)) {
        .lapse_use_python_dl <<- TRUE
      }
      FALSE
    })
  }

  if (!ok) {
    Sys.setenv(LAPSE_DL_URL = url, LAPSE_DL_DEST = dest_path)
    rc <- system2("python", c("-c", shQuote(
      "import os, urllib.request; req=urllib.request.Request(os.environ['LAPSE_DL_URL'], headers={'User-Agent':'LAPSE-Research-Pipeline/1.0'}); data=urllib.request.urlopen(req, timeout=30).read(); open(os.environ['LAPSE_DL_DEST'], 'wb').write(data)"
    )))
    if (rc != 0) stop("Failed to download ", url)
  }
  file.info(dest_path)$size
}

#' Fetch BC Laws XML (single document or multi-part directory)
fetch_bc_statute_xml <- function(instrument_id, source_locator,
                                 out_root = here("data", "raw_xml", "provincial"),
                                 refresh = FALSE) {
  base_civix <- "https://www.bclaws.gov.bc.ca/civix/"

  if (grepl("^document/id/", source_locator)) {
    dest_file <- file.path(out_root, paste0(instrument_id, ".xml"))
    if (!file.exists(dest_file) || isTRUE(refresh) || file.info(dest_file)$size < 100) {
      url <- paste0(base_civix, source_locator)
      download_xml_file(url, dest_file)
      Sys.sleep(0.15)
    }
    doc <- read_xml(dest_file)
    if (tolower(xml_name(xml_root(doc))) == "html") {
      unlink(dest_file)
      stop("BC CiviX returned HTML (multi-part TOC?) instead of XML for ", instrument_id)
    }
    return(list(status = "ok", n_parts = 1L, bytes = file.info(dest_file)$size, local_paths = dest_file))
  }

  if (grepl("^content/complete/", source_locator)) {
    stat_dir <- file.path(out_root, instrument_id)
    dir.create(stat_dir, recursive = TRUE, showWarnings = FALSE)
    existing_parts <- sort(list.files(stat_dir, pattern = "\\.xml$", full.names = TRUE))

    if (length(existing_parts) == 0 || isTRUE(refresh)) {
      dir_url <- paste0(base_civix, sub("/+$", "", source_locator), "/")
      idx_tmp <- tempfile(fileext = ".xml")
      download_xml_file(dir_url, idx_tmp)
      idx_xml <- read_xml(idx_tmp)
      unlink(idx_tmp)

      docs <- xml_find_all(idx_xml, ".//document")
      if (length(docs) == 0) stop("No <document> entries returned by BC CiviX index: ", dir_url)

      parts <- rbindlist(lapply(docs, function(d) {
        data.table(
          title = xml_text(xml_find_first(d, "./CIVIX_DOCUMENT_TITLE")),
          doc_id = xml_text(xml_find_first(d, "./CIVIX_DOCUMENT_ID")),
          doc_type = xml_text(xml_find_first(d, "./CIVIX_DOCUMENT_TYPE")),
          ext = xml_text(xml_find_first(d, "./CIVIX_DOCUMENT_EXT")),
          order = suppressWarnings(as.integer(xml_text(xml_find_first(d, "./CIVIX_DOCUMENT_ORDER"))))
        )
      }))
      parts <- parts[doc_type == "document" & tolower(ext) == "xml"][order(order)]
      if (nrow(parts) == 0) stop("No XML parts found in BC CiviX directory: ", dir_url)

      local_paths <- character(nrow(parts))
      for (k in seq_len(nrow(parts))) {
        part_file <- file.path(stat_dir, sprintf("%03d_%s.xml", parts$order[k], parts$doc_id[k]))
        part_url <- sprintf("%sdocument/id/complete/statreg/%s/xml", base_civix, parts$doc_id[k])
        download_xml_file(part_url, part_file)
        local_paths[k] <- part_file
        Sys.sleep(0.15)
      }
    } else {
      local_paths <- existing_parts
    }

    total_bytes <- sum(file.info(local_paths)$size, na.rm = TRUE)
    return(list(status = "ok", n_parts = length(local_paths), bytes = total_bytes, local_paths = local_paths))
  }

  stop("Unrecognized BC source_locator format: ", source_locator)
}

#' Run full XML acquisition step
run_fetch_xml <- function(refresh_federal = FALSE, refresh_bc = FALSE) {
  manifest <- fread(here("data", "statute_manifest.csv"), colClasses = "character", encoding = "UTF-8")
  included <- manifest[include == "TRUE"]

  # 1. Federal
  fed_info <- fetch_federal_xml_repo(refresh = refresh_federal)
  fed_rows <- included[source_format == "federal_xml"]
  fed_resolved <- vapply(seq_len(nrow(fed_rows)), function(i) {
    resolve_federal_xml_path(fed_info$repo_dir, fed_rows$source_locator[i], fed_rows$instrument_id[i])
  }, character(1))

  missing_fed <- fed_rows[is.na(fed_resolved)]
  if (nrow(missing_fed) > 0) {
    warning(sprintf("%d federal XML files were not found in laws-lois-xml: %s",
                    nrow(missing_fed), paste(missing_fed$instrument_id, collapse = ", ")))
  } else {
    cat(sprintf("All %d included federal XML files verified in laws-lois-xml (SHA: %s).\n",
                nrow(fed_rows), substr(fed_info$sha, 1, 8)))
  }

  # 2. Provincial (BC)
  bc_rows <- included[source_format == "bc_civix_xml"]
  cat(sprintf("Fetching/verifying %d BC provincial statutes via CiviX XML API...\n", nrow(bc_rows)))
  bc_logs <- vector("list", nrow(bc_rows))

  for (i in seq_len(nrow(bc_rows))) {
    id <- bc_rows$instrument_id[i]
    loc <- bc_rows$source_locator[i]
    res <- tryCatch(
      fetch_bc_statute_xml(id, loc, refresh = refresh_bc),
      error = function(e) list(status = paste("error:", e$message), n_parts = 0L, bytes = 0, local_paths = NA_character_)
    )
    bc_logs[[i]] <- data.table(
      instrument_id = id,
      legislation_name = bc_rows$legislation_name[i],
      status = res$status,
      n_parts = res$n_parts,
      bytes = res$bytes,
      fetched_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    )
    if (i %% 20 == 0 || i == nrow(bc_rows)) {
      cat(sprintf("  BC progress: %d/%d\n", i, nrow(bc_rows)))
    }
  }

  bc_log_dt <- rbindlist(bc_logs)
  fwrite(bc_log_dt, here("data", "raw_xml", "bc_fetch_log.csv"))

  meta_dt <- data.table(
    source = c("federal_laws_lois_xml", "bc_civix_xml"),
    version_or_sha = c(fed_info$sha, format(Sys.Date(), "%Y-%m-%d")),
    source_date = c(fed_info$commit_date, format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
    n_included = c(sum(!is.na(fed_resolved)), sum(bc_log_dt$status == "ok")),
    n_missing_or_error = c(sum(is.na(fed_resolved)), sum(bc_log_dt$status != "ok"))
  )
  fwrite(meta_dt, here("data", "raw_xml", "fetch_metadata.csv"))

  if (any(bc_log_dt$status != "ok")) {
    bad <- bc_log_dt[status != "ok"]
    stop(sprintf("%d BC statutes failed to fetch: %s", nrow(bad), paste(bad$instrument_id, collapse = ", ")))
  }

  invisible(meta_dt)
}

if (sys.nframe() == 0) {
  run_fetch_xml(refresh_federal = FALSE, refresh_bc = FALSE)
  notify_done()
}
