################################################################################
# Title: BC Laws CiviX XML Parser
# Purpose:
#   Parses British Columbia Acts, Regulations, and Codes fetched from the
#   BC Laws CiviX XML API into normalized Legistics paragraphs and definitions.
################################################################################

library(xml2)
library(data.table)
library(stringr)

#' Extract text of a BC <text> node cleanly
bc_node_text <- function(node) {
  if (length(node) == 0 || inherits(node, "xml_missing")) return(NA_character_)
  clean_legislative_text(xml_text(node))
}

#' Extract metadata from BC XML file(s)
parse_bc_metadata <- function(xml_paths, manifest_row = NULL) {
  if (length(xml_paths) == 0 || !file.exists(xml_paths[1])) {
    stop("BC XML file not found: ", paste(xml_paths, collapse = ", "))
  }
  doc <- read_xml(xml_paths[1])

  first_txt <- function(xp) {
    n <- xml_find_first(doc, xp)
    if (inherits(n, "xml_missing")) return(NA_character_)
    clean_legislative_text(xml_text(n))
  }

  title <- first_txt("/*/*[local-name()='title']")
  act_title <- first_txt("/*/*[local-name()='acttitle']")
  regnum <- first_txt("/*/*[local-name()='regnum']")
  chapter <- first_txt("/*/*[local-name()='chapter']")
  yearenacted <- first_txt("/*/*[local-name()='yearenacted']")
  assented <- first_txt("/*/*[local-name()='assentedto']")
  amsincluded <- first_txt("/*/*[local-name()='amsincluded']")

  # Extract last amended date from amsincluded or <reg:amend effective="...">
  last_amended <- NA_character_
  if (!is.na(amsincluded) && nzchar(amsincluded)) {
    m <- str_match(amsincluded, "(?i)last amended\\s+([A-Za-z]+\\s+\\d{1,2},\\s+\\d{4})")
    if (!is.na(m[1, 2])) {
      parsed <- suppressWarnings(as.Date(m[1, 2], format = "%B %d, %Y"))
      if (!is.na(parsed)) last_amended <- format(parsed, "%Y-%m-%d")
    }
  }
  if (is.na(last_amended)) {
    eff_attrs <- xml_attr(xml_find_all(doc, "/*/*[local-name()='amend']"), "effective")
    eff_attrs <- eff_attrs[!is.na(eff_attrs) & grepl("^\\d{4}-\\d{2}-\\d{2}$", eff_attrs)]
    if (length(eff_attrs) > 0) last_amended <- max(eff_attrs)
  }

  inst_num <- if (!is.na(regnum) && nzchar(regnum)) {
    paste0("B.C. Reg. ", regnum)
  } else if (!is.na(chapter) && !is.na(yearenacted)) {
    paste0("S.B.C. ", yearenacted, ", c. ", chapter)
  } else {
    NA_character_
  }

  list(
    official_title = title,
    enabling_act_name = act_title,
    instrument_number = inst_num,
    consolidation_date = NA_character_,
    last_amended_date = last_amended,
    enacted_or_assented = assented
  )
}

#' Parse one or more BC Laws XML files into paragraphs + definitions
parse_bc_xml <- function(xml_paths, legislation_id) {
  para_rows <- list()
  def_rows <- list()
  p_idx <- 0L
  d_idx <- 0L

  add_para <- function(section_id, heading, text, subsection_lbl = NA_character_,
                       paragraph_lbl = NA_character_, subparagraph_lbl = NA_character_,
                       element_type = "clause", section_heading = NA_character_,
                       lims_id = NA_character_) {
    if (is.na(text) || !nzchar(text)) return(invisible(NULL))
    if (grepl("^\\[(Repealed|Spent|Not in force)\\b", text, ignore.case = TRUE)) return(invisible(NULL))
    p_idx <<- p_idx + 1L
    para_rows[[p_idx]] <<- list(
      legislation_id = as.integer(legislation_id),
      Section = section_id,
      Heading = heading,
      Paragraph = text,
      subsection_label = subsection_lbl,
      paragraph_label = paragraph_lbl,
      subparagraph_label = subparagraph_lbl,
      element_type = element_type,
      section_heading = section_heading,
      lims_id = lims_id,
      inforce_start_date = NA_character_,
      last_amended_date = NA_character_
    )
  }

  add_def <- function(section_id, term, def_text, lims_id = NA_character_) {
    if (is.na(term) || !nzchar(term) || is.na(def_text) || !nzchar(def_text)) return(invisible(NULL))
    d_idx <<- d_idx + 1L
    def_rows[[d_idx]] <<- list(
      legislation_id = as.integer(legislation_id),
      Section = section_id,
      defined_term = term,
      definition_text = def_text,
      lims_id = lims_id
    )
  }

  # Recursively walk clause children inside a section
  walk_children <- function(node, section_id, heading, section_heading,
                            subsec_lbl = NA_character_, para_lbl = NA_character_,
                            subpara_lbl = NA_character_, default_type = "section_chapeau") {
    children <- xml_children(node)
    for (ch in children) {
      nm <- xml_name(ch)
      if (nm %in% c("editorialnote", "conseqhead", "conseqnote", "num", "marginalnote", "amend")) next

      if (nm == "text") {
        txt <- bc_node_text(ch)
        node_id <- xml_attr(node, "id") %||% NA_character_
        add_para(section_id, heading, txt, subsec_lbl, para_lbl, subpara_lbl,
                 default_type, section_heading, node_id)
      } else if (nm == "subsection") {
        lbl <- bc_node_text(xml_find_first(ch, "./*[local-name()='num']"))
        walk_children(ch, section_id, heading, section_heading,
                      subsec_lbl = lbl, para_lbl = NA_character_, subpara_lbl = NA_character_,
                      default_type = "subsection")
      } else if (nm == "definition") {
        # Capture direct definition <text> and recurse into any nested paragraphs
        def_id <- xml_attr(ch, "id") %||% NA_character_
        direct_texts <- xml_find_all(ch, "./*[local-name()='text']")
        full_def <- paste(vapply(direct_texts, bc_node_text, character(1)), collapse = " ")
        term_node <- xml_find_first(ch, ".//*[local-name()='term']")
        term_txt <- if (!inherits(term_node, "xml_missing")) bc_node_text(term_node) else NA_character_
        if (!is.na(term_txt) && nzchar(full_def)) {
          add_def(section_id, term_txt, full_def, def_id)
        }
        walk_children(ch, section_id, heading, section_heading,
                      subsec_lbl = subsec_lbl, para_lbl = para_lbl, subpara_lbl = subpara_lbl,
                      default_type = "definition")
      } else if (nm == "paragraph") {
        lbl <- bc_node_text(xml_find_first(ch, "./*[local-name()='num']"))
        walk_children(ch, section_id, heading, section_heading,
                      subsec_lbl = subsec_lbl, para_lbl = lbl, subpara_lbl = NA_character_,
                      default_type = "paragraph")
      } else if (nm == "subparagraph") {
        lbl <- bc_node_text(xml_find_first(ch, "./*[local-name()='num']"))
        walk_children(ch, section_id, heading, section_heading,
                      subsec_lbl = subsec_lbl, para_lbl = para_lbl, subpara_lbl = lbl,
                      default_type = "subparagraph")
      } else if (nm == "clause") {
        lbl <- bc_node_text(xml_find_first(ch, "./*[local-name()='num']"))
        walk_children(ch, section_id, heading, section_heading,
                      subsec_lbl = subsec_lbl, para_lbl = para_lbl, subpara_lbl = lbl,
                      default_type = "clause")
      } else if (nm %in% c("indent1", "indent2", "desc", "note")) {
        txt <- bc_node_text(ch)
        node_id <- xml_attr(ch, "id") %||% NA_character_
        add_para(section_id, heading, txt, subsec_lbl, para_lbl, subpara_lbl,
                 default_type, section_heading, node_id)
      }
    }
  }

  for (xp in xml_paths) {
    doc <- read_xml(xp)
    content_nodes <- xml_find_all(doc, "/*/*[local-name()='content' or local-name()='schedule']")
    if (length(content_nodes) == 0) content_nodes <- list(xml_root(doc))

    for (cn in content_nodes) {
      # Walk block structure tracking part/division headings and schedules
      walk_blocks <- function(container, cur_heading = NA_character_, cur_schedule = NA_character_) {
        for (el in xml_children(container)) {
          nm <- xml_name(el)
          if (nm %in% c("editorialnote", "conseqhead", "conseqnote")) next

          if (nm %in% c("part", "division", "subdivision")) {
            pnum <- bc_node_text(xml_find_first(el, "./*[local-name()='num']"))
            ptxt <- bc_node_text(xml_find_first(el, "./*[local-name()='text']"))
            new_heading <- paste(na.omit(c(
              if (!is.na(pnum) && nzchar(pnum)) paste(tools::toTitleCase(nm), pnum) else NULL,
              if (!is.na(ptxt) && nzchar(ptxt)) ptxt else NULL
            )), collapse = " - ")
            if (!nzchar(new_heading)) new_heading <- cur_heading
            walk_blocks(el, cur_heading = new_heading, cur_schedule = cur_schedule)
          } else if (nm == "schedule") {
            snum <- bc_node_text(xml_find_first(el, "./*[local-name()='num']"))
            stitle <- bc_node_text(xml_find_first(el, "./*[local-name()='scheduletitle']"))
            sched_lbl <- if (!is.na(snum) && nzchar(snum)) paste0("Schedule ", snum) else "Schedule"
            sched_head <- paste(na.omit(c(sched_lbl, stitle)), collapse = " - ")
            walk_blocks(el, cur_heading = sched_head, cur_schedule = sched_lbl)
          } else if (nm == "section") {
            sec_num <- bc_node_text(xml_find_first(el, "./*[local-name()='num']"))
            if (is.na(sec_num) || !nzchar(sec_num)) sec_num <- "Unnumbered"
            sec_id <- if (!is.na(cur_schedule)) paste0(cur_schedule, "-", sec_num) else sec_num
            marg <- bc_node_text(xml_find_first(el, "./*[local-name()='marginalnote']"))
            heading <- if (!is.na(marg) && nzchar(marg)) marg else cur_heading
            walk_children(el, section_id = sec_id, heading = heading,
                          section_heading = cur_heading, default_type = "section_chapeau")
          } else if (!is.na(cur_schedule) && nm %in% c("text", "indent1", "subsection", "paragraph", "definition")) {
            # Direct schedule content outside <section>
            if (nm %in% c("text", "indent1")) {
              add_para(cur_schedule, cur_heading, bc_node_text(el),
                       element_type = "schedule_item", section_heading = cur_heading,
                       lims_id = xml_attr(el, "id") %||% NA_character_)
            } else {
              walk_children(el, section_id = cur_schedule, heading = cur_heading,
                            section_heading = cur_heading, default_type = "schedule_item")
            }
          }
        }
      }
      walk_blocks(cn)
    }
  }

  paragraphs_dt <- if (length(para_rows) > 0) rbindlist(para_rows) else data.table(
    legislation_id = integer(), Section = character(), Heading = character(),
    Paragraph = character(), subsection_label = character(), paragraph_label = character(),
    subparagraph_label = character(), element_type = character(), section_heading = character(),
    lims_id = character(), inforce_start_date = character(), last_amended_date = character()
  )

  defs_dt <- if (length(def_rows) > 0) rbindlist(def_rows) else data.table(
    legislation_id = integer(), Section = character(), defined_term = character(),
    definition_text = character(), lims_id = character()
  )

  list(paragraphs = paragraphs_dt, definitions = defs_dt)
}

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || is.na(a)) b else a
