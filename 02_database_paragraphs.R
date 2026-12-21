################################################################################
# Title: Database Paragraph & Definition Tables (XML-Backed)
# Purpose:
#   Parses Federal LIMS XML and BC Laws CiviX XML for all statutes in
#   LegislationMetadata, preserving Legistics hierarchy and definitions.
################################################################################

library(here)
library(data.table)
library(xml2)
library(stringi)
library(stringr)
library(DBI)
library(RSQLite)

if (!exists("init_pipeline_root", mode = "function")) {
  utils_candidates <- c("R/utils.R", "LAPSE_pipeline/R/utils.R")
  utils_path <- utils_candidates[file.exists(utils_candidates)][1]
  if (is.na(utils_path)) stop("Cannot locate R/utils.R")
  source(utils_path)
}
init_pipeline_root()

source(here("R", "parse_federal_xml.R"))
source(here("R", "parse_bc_xml.R"))
source(here("01_database_legislation.R"))

#' Assign parent-child statutory hierarchy across parsed Legistics clauses
#'
#' Resolves parent_paragraph_id, root_paragraph_id, and clause_depth within each
#' (legislation_id, Section) reading sequence using Legistics structural levels
#' (section_chapeau -> subsection / definition -> paragraph -> subparagraph -> clause).
#'
#' @param dt data.table with paragraph_id, legislation_id, Section,
#'   subsection_label, paragraph_label, subparagraph_label, element_type.
#' @return data.table with integer columns parent_paragraph_id,
#'   root_paragraph_id, and clause_depth added/updated.
assign_parent_child_hierarchy <- function(dt) {
  out <- copy(as.data.table(dt))
  n <- nrow(out)
  if (n == 0L) {
    out[, `:=`(
      parent_paragraph_id = integer(),
      root_paragraph_id = integer(),
      clause_depth = integer()
    )]
    return(out)
  }

  pids      <- as.integer(out$paragraph_id)
  lids      <- as.character(out$legislation_id)
  secs      <- fifelse(is.na(out$Section), "", as.character(out$Section))
  sub_lbls  <- fifelse(is.na(out$subsection_label), "", as.character(out$subsection_label))
  para_lbls <- fifelse(is.na(out$paragraph_label), "", as.character(out$paragraph_label))
  subp_lbls <- fifelse(is.na(out$subparagraph_label), "", as.character(out$subparagraph_label))
  etypes    <- fifelse(is.na(out$element_type), "", as.character(out$element_type))

  parent_ids <- rep(NA_integer_, n)

  sec_roots     <- new.env(hash = TRUE, parent = emptyenv())
  def_roots     <- new.env(hash = TRUE, parent = emptyenv())
  subsec_roots  <- new.env(hash = TRUE, parent = emptyenv())
  para_roots    <- new.env(hash = TRUE, parent = emptyenv())
  subpara_roots <- new.env(hash = TRUE, parent = emptyenv())

  get_val <- function(env, key) {
    val <- env[[key]]
    if (is.null(val)) NA_integer_ else val
  }

  for (i in seq_len(n)) {
    pid  <- pids[i]
    et   <- etypes[i]
    skey <- paste0(lids[i], "\r", secs[i])
    subl <- sub_lbls[i]
    parl <- para_lbls[i]
    spl  <- subp_lbls[i]

    sub_key  <- if (nzchar(subl)) paste0(skey, "\r", subl) else NULL
    par_key  <- if (nzchar(parl)) paste0(skey, "\r", subl, "\r", parl) else NULL
    subp_key <- if (nzchar(spl))  paste0(skey, "\r", subl, "\r", parl, "\r", spl) else NULL

    if (et == "schedule_item") {
      parent_ids[i] <- NA_integer_
      next
    }

    if (et == "section_chapeau") {
      parent_ids[i] <- NA_integer_
      if (is.null(sec_roots[[skey]])) sec_roots[[skey]] <- pid
      def_roots[[skey]] <- NULL
      next
    }

    if (et == "definition") {
      p <- NA_integer_
      if (!is.null(sub_key)) p <- get_val(subsec_roots, sub_key)
      if (is.na(p)) p <- get_val(sec_roots, skey)
      parent_ids[i] <- p
      if (!nzchar(parl) && !nzchar(spl)) {
        def_roots[[skey]] <- list(pid = pid, subl = subl)
      }
      next
    }

    if (et == "subsection") {
      parent_ids[i] <- get_val(sec_roots, skey)
      if (!is.null(sub_key) && is.null(subsec_roots[[sub_key]])) {
        subsec_roots[[sub_key]] <- pid
      }
      def_roots[[skey]] <- NULL
      next
    }

    if (et == "paragraph") {
      p <- NA_integer_
      d_info <- def_roots[[skey]]
      if (!is.null(d_info) && identical(d_info$subl, subl)) {
        p <- d_info$pid
      }
      if (is.na(p) && !is.null(sub_key)) p <- get_val(subsec_roots, sub_key)
      if (is.na(p)) p <- get_val(sec_roots, skey)
      parent_ids[i] <- p
      if (!is.null(par_key) && is.null(para_roots[[par_key]])) {
        para_roots[[par_key]] <- pid
      }
      next
    }

    if (et == "subparagraph") {
      p <- NA_integer_
      if (!is.null(par_key)) p <- get_val(para_roots, par_key)
      if (is.na(p) && !is.null(sub_key)) p <- get_val(subsec_roots, sub_key)
      d_info <- def_roots[[skey]]
      if (is.na(p) && !is.null(d_info) && identical(d_info$subl, subl)) {
        p <- d_info$pid
      }
      if (is.na(p)) p <- get_val(sec_roots, skey)
      parent_ids[i] <- p
      if (!is.null(subp_key) && is.null(subpara_roots[[subp_key]])) {
        subpara_roots[[subp_key]] <- pid
      }
      next
    }

    if (et == "clause") {
      p <- NA_integer_
      if (!is.null(subp_key)) p <- get_val(subpara_roots, subp_key)
      if (is.na(p) && !is.null(par_key)) p <- get_val(para_roots, par_key)
      if (is.na(p) && !is.null(sub_key)) p <- get_val(subsec_roots, sub_key)
      d_info <- def_roots[[skey]]
      if (is.na(p) && !is.null(d_info) && identical(d_info$subl, subl)) {
        p <- d_info$pid
      }
      if (is.na(p)) p <- get_val(sec_roots, skey)
      parent_ids[i] <- p
      next
    }

    # Fallback for any unexpected element_type
    parent_ids[i] <- get_val(sec_roots, skey)
  }

  # Vectorized resolution of root_paragraph_id and clause_depth (max 10 hops)
  cur <- pids
  par <- parent_ids
  depth <- rep(0L, n)
  for (step in seq_len(10L)) {
    has_par <- !is.na(par)
    if (!any(has_par)) break
    idx <- match(par[has_par], pids)
    valid <- !is.na(idx)
    if (!any(valid)) break
    pos <- which(has_par)[valid]
    next_par <- parent_ids[idx[valid]]
    # Guard against accidental self/cycle references
    keep <- !is.na(next_par) & (next_par != pids[pos])
    cur[pos] <- pids[idx[valid]]
    depth[pos] <- depth[pos] + 1L
    par[pos] <- fifelse(keep, next_par, NA_integer_)
    par[which(has_par)[!valid]] <- NA_integer_
  }

  out[, `:=`(
    parent_paragraph_id = parent_ids,
    root_paragraph_id = cur,
    clause_depth = depth
  )]
  out
}

run_database_paragraphs <- function() {
  db_path <- here("output", "legislation.db")
  if (!file.exists(db_path)) stop("Missing output/legislation.db; run 01_database_legislation.R first.")

  conn <- dbConnect(SQLite(), dbname = db_path)
  on.exit(dbDisconnect(conn), add = TRUE)

  legislation_table <- as.data.table(dbReadTable(conn, "LegislationMetadata"))
  n_stat <- nrow(legislation_table)
  cat(sprintf("Parsing XML clauses for %d statutes...\n", n_stat))

  all_paras <- vector("list", n_stat)
  all_defs <- vector("list", n_stat)
  bad_files <- character()

  for (i in seq_len(n_stat)) {
    row <- legislation_table[i]
    xml_paths <- get_cached_xml_paths(row)
    if (length(xml_paths) == 0) {
      bad_files <- c(bad_files, row$instrument_id)
      next
    }

    parsed <- tryCatch({
      if (row$source_format == "federal_xml") {
        parse_federal_xml(xml_paths[1], row$legislation_id)
      } else {
        parse_bc_xml(xml_paths, row$legislation_id)
      }
    }, error = function(e) {
      warning(sprintf("XML parse error in %s (%s): %s", row$legislation_name, row$instrument_id, e$message))
      bad_files <<- c(bad_files, row$instrument_id)
      NULL
    })

    if (!is.null(parsed)) {
      all_paras[[i]] <- parsed$paragraphs
      all_defs[[i]] <- parsed$definitions
    }

    if (i %% 25 == 0 || i == n_stat) {
      cat(sprintf("  Parsed %d/%d statutes\n", i, n_stat))
    }
  }

  paragraph_table <- rbindlist(Filter(Negate(is.null), all_paras), fill = TRUE)
  definitions_table <- rbindlist(Filter(Negate(is.null), all_defs), fill = TRUE)

  # Clean, assign primary keys, and build parent-child Legistics hierarchy
  paragraph_table <- paragraph_table[!is.na(Section) & !is.na(Paragraph) & nzchar(Paragraph)]
  paragraph_table[, paragraph_id := .I]
  paragraph_table <- assign_parent_child_hierarchy(paragraph_table)
  setcolorder(paragraph_table, c(
    "paragraph_id", "parent_paragraph_id", "root_paragraph_id", "clause_depth",
    "legislation_id", "Section", "Heading", "Paragraph",
    "subsection_label", "paragraph_label", "subparagraph_label",
    "element_type", "section_heading", "lims_id",
    "inforce_start_date", "last_amended_date"
  ))

  if (nrow(definitions_table) > 0) {
    definitions_table[, definition_id := .I]
    setcolorder(definitions_table, c("definition_id", "legislation_id", "Section", "defined_term", "definition_text", "lims_id"))
  }

  dbWriteTable(conn, "LegislationParagraphs", paragraph_table, overwrite = TRUE)
  dbWriteTable(conn, "LegislationDefinitions", definitions_table, overwrite = TRUE)

  # Create SQLite indexes for downstream joins and dashboard queries
  dbExecute(conn, "CREATE INDEX IF NOT EXISTS idx_para_leg_sec ON LegislationParagraphs (legislation_id, Section)")
  dbExecute(conn, "CREATE INDEX IF NOT EXISTS idx_para_id ON LegislationParagraphs (paragraph_id)")
  dbExecute(conn, "CREATE INDEX IF NOT EXISTS idx_para_parent ON LegislationParagraphs (parent_paragraph_id)")
  dbExecute(conn, "CREATE INDEX IF NOT EXISTS idx_para_root ON LegislationParagraphs (root_paragraph_id)")

  if (length(bad_files) > 0) {
    writeLines(bad_files, here("output", "bad_xml_files.txt"))
    stop(sprintf("Failed to parse %d XML files: %s", length(bad_files), paste(bad_files, collapse = ", ")))
  }

  cat(sprintf("Saved LegislationParagraphs (%d clauses) and LegislationDefinitions (%d terms).\n",
              nrow(paragraph_table), nrow(definitions_table)))
  invisible(list(paragraphs = paragraph_table, definitions = definitions_table))
}

if (sys.nframe() == 0) {
  run_database_paragraphs()
  notify_done()
}
