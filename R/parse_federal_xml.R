################################################################################
# Title: Federal Justice Canada LIMS XML Parser
# Purpose:
#   Parses consolidated Canadian federal Acts and Regulations from
#   justicecanada/laws-lois-xml into normalized Legistics paragraphs and
#   statutory definitions.
################################################################################

library(xml2)
library(data.table)
library(stringr)

#' Extract text from an XML node while ignoring nested Repealed/HistoricalNote/Footnote tags
fed_clean_node_text <- function(node) {
  if (length(node) == 0 || inherits(node, "xml_missing")) return(NA_character_)
  # Check if the node is purely repealed
  if (!inherits(xml_find_first(node, "./Repealed"), "xml_missing")) {
    # If there is no meaningful non-repealed text, return empty
    non_rep <- xml_find_all(node, "./text() | ./*[not(self::Repealed or self::Footnote or self::HistoricalNote)]")
    txt <- clean_legislative_text(paste(xml_text(non_rep), collapse = " "))
    return(txt)
  }
  clean_legislative_text(xml_text(node))
}

#' Format YYYY/MM/DD sub-nodes into ISO date string
fed_parse_date_node <- function(date_node) {
  if (length(date_node) == 0 || inherits(date_node, "xml_missing")) return(NA_character_)
  y <- trimws(xml_text(xml_find_first(date_node, "./YYYY")))
  m <- trimws(xml_text(xml_find_first(date_node, "./MM")))
  d <- trimws(xml_text(xml_find_first(date_node, "./DD")))
  if (is.na(y) || !nzchar(y) || is.na(m) || !nzchar(m) || is.na(d) || !nzchar(d)) {
    return(NA_character_)
  }
  sprintf("%04d-%02d-%02d", as.integer(y), as.integer(m), as.integer(d))
}

#' Extract metadata from a federal LIMS XML file
parse_federal_metadata <- function(xml_path, manifest_row = NULL) {
  if (!file.exists(xml_path)) stop("Federal XML file not found: ", xml_path)
  doc <- read_xml(xml_path)
  root <- xml_root(doc)

  first_txt <- function(xp) {
    n <- xml_find_first(doc, xp)
    if (inherits(n, "xml_missing")) return(NA_character_)
    clean_legislative_text(xml_text(n))
  }

  short_title <- first_txt("//Identification/ShortTitle")
  long_title <- first_txt("//Identification/LongTitle")
  official_title <- if (!is.na(short_title) && nzchar(short_title)) short_title else long_title

  cons_num <- first_txt("//Identification/Chapter/ConsolidatedNumber")
  inst_num <- first_txt("//Identification/InstrumentNumber")
  instrument_number <- if (!is.na(inst_num) && nzchar(inst_num)) inst_num else cons_num

  cons_date_node <- xml_find_first(doc, "//Identification/ConsolidationDate/Date")
  if (inherits(cons_date_node, "xml_missing")) {
    cons_date_node <- xml_find_first(doc, "//Identification/BillHistory/Stages[@stage='consolidation']/Date")
  }
  consolidation_date <- fed_parse_date_node(cons_date_node)

  last_amended_date <- xml_attr(root, "lastAmendedDate")
  if (is.na(last_amended_date)) last_amended_date <- xml_attr(root, "pit-date")

  enabling_xref <- xml_find_first(doc, "//Identification/EnablingAuthority/XRefExternal")
  enabling_act_name <- if (!inherits(enabling_xref, "xml_missing")) {
    tools::toTitleCase(tolower(clean_legislative_text(xml_text(enabling_xref))))
  } else NA_character_
  enabling_act_id <- if (!inherits(enabling_xref, "xml_missing")) {
    xml_attr(enabling_xref, "link")
  } else NA_character_

  list(
    official_title = official_title,
    enabling_act_name = enabling_act_name,
    enabling_act_id = enabling_act_id,
    instrument_number = instrument_number,
    consolidation_date = consolidation_date,
    last_amended_date = last_amended_date
  )
}

#' Parse a federal LIMS XML file into paragraphs + definitions
parse_federal_xml <- function(xml_path, legislation_id) {
  if (!file.exists(xml_path)) stop("Federal XML file not found: ", xml_path)
  doc <- read_xml(xml_path)
  root <- xml_root(doc)

  para_rows <- list()
  table_chunks <- list()
  def_rows <- list()
  p_idx <- 0L
  t_idx <- 0L
  d_idx <- 0L

  add_para <- function(section_id, heading, text, subsection_lbl = NA_character_,
                       paragraph_lbl = NA_character_, subparagraph_lbl = NA_character_,
                       element_type = "clause", section_heading = NA_character_,
                       lims_id = NA_character_, inforce = NA_character_, amended = NA_character_) {
    if (is.na(text) || !nzchar(text)) return(invisible(NULL))
    if (grepl("^\\[Repealed\\b", text, ignore.case = TRUE)) return(invisible(NULL))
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
      inforce_start_date = inforce,
      last_amended_date = amended
    )
  }

  add_def <- function(section_id, term, def_text, lims_id = NA_character_) {
    if (is.na(term) || !nzchar(term) || is.na(def_text) || !nzchar(def_text)) return(invisible(NULL))
    if (grepl("^\\[Repealed\\b", def_text, ignore.case = TRUE)) return(invisible(NULL))
    d_idx <<- d_idx + 1L
    def_rows[[d_idx]] <<- list(
      legislation_id = as.integer(legislation_id),
      Section = section_id,
      defined_term = term,
      definition_text = def_text,
      lims_id = lims_id
    )
  }

  get_lims_attr <- function(node, attr_name) {
    val <- xml_attr(node, attr_name)
    if (is.na(val) || !nzchar(val)) NA_character_ else val
  }

  walk_clause_children <- function(node, section_id, heading, section_heading,
                                   subsec_lbl = NA_character_, para_lbl = NA_character_,
                                   subpara_lbl = NA_character_, default_type = "section_chapeau") {
    for (ch in xml_children(node)) {
      nm <- xml_name(ch)
      if (nm %in% c("MarginalNote", "Label", "HistoricalNote", "Footnote", "Repealed")) next

      if (nm == "Text") {
        txt <- fed_clean_node_text(ch)
        node_id <- get_lims_attr(ch, "id")
        if (is.na(node_id)) node_id <- get_lims_attr(node, "id")
        inforce <- get_lims_attr(ch, "inforce-start-date")
        if (is.na(inforce)) inforce <- get_lims_attr(node, "inforce-start-date")
        amended <- get_lims_attr(ch, "lastAmendedDate")
        if (is.na(amended)) amended <- get_lims_attr(node, "lastAmendedDate")
        add_para(section_id, heading, txt, subsec_lbl, para_lbl, subpara_lbl,
                 default_type, section_heading, node_id, inforce, amended)
      } else if (nm == "Subsection") {
        lbl <- clean_legislative_text(xml_text(xml_find_first(ch, "./Label")))
        sub_marg <- clean_legislative_text(xml_text(xml_find_first(ch, "./MarginalNote")))
        eff_heading <- if (!is.na(sub_marg) && nzchar(sub_marg)) sub_marg else heading
        walk_clause_children(ch, section_id, eff_heading, section_heading,
                             subsec_lbl = lbl, para_lbl = NA_character_, subpara_lbl = NA_character_,
                             default_type = "subsection")
      } else if (nm == "Definition") {
        def_id <- get_lims_attr(ch, "id")
        direct_texts <- xml_find_all(ch, "./Text")
        full_def <- clean_legislative_text(paste(vapply(direct_texts, fed_clean_node_text, character(1)), collapse = " "))
        term_node <- xml_find_first(ch, ".//DefinedTermEn")
        term_txt <- if (!inherits(term_node, "xml_missing")) clean_legislative_text(xml_text(term_node)) else NA_character_
        if (!is.na(term_txt) && nzchar(full_def)) {
          add_def(section_id, term_txt, full_def, def_id)
        }
        walk_clause_children(ch, section_id, heading, section_heading,
                             subsec_lbl = subsec_lbl, para_lbl = para_lbl, subpara_lbl = subpara_lbl,
                             default_type = "definition")
      } else if (nm == "Paragraph") {
        lbl <- clean_legislative_text(xml_text(xml_find_first(ch, "./Label")))
        walk_clause_children(ch, section_id, heading, section_heading,
                             subsec_lbl = subsec_lbl, para_lbl = lbl, subpara_lbl = NA_character_,
                             default_type = "paragraph")
      } else if (nm == "Subparagraph") {
        lbl <- clean_legislative_text(xml_text(xml_find_first(ch, "./Label")))
        walk_clause_children(ch, section_id, heading, section_heading,
                             subsec_lbl = subsec_lbl, para_lbl = para_lbl, subpara_lbl = lbl,
                             default_type = "subparagraph")
      } else if (nm %in% c("Clause", "Subclause")) {
        lbl <- clean_legislative_text(xml_text(xml_find_first(ch, "./Label")))
        walk_clause_children(ch, section_id, heading, section_heading,
                             subsec_lbl = subsec_lbl, para_lbl = para_lbl, subpara_lbl = lbl,
                             default_type = "clause")
      } else if (nm == "ContinuedSectionSubsection" || nm == "ContinuedParagraph" ||
                 nm == "ContinuedSubparagraph" || nm == "ContinuedDefinition") {
        walk_clause_children(ch, section_id, heading, section_heading,
                             subsec_lbl = subsec_lbl, para_lbl = para_lbl, subpara_lbl = subpara_lbl,
                             default_type = default_type)
      } else if (nm == "FormulaGroup") {
        f_txt <- clean_legislative_text(xml_text(ch))
        add_para(section_id, heading, f_txt, subsec_lbl, para_lbl, subpara_lbl,
                 default_type, section_heading, get_lims_attr(ch, "id"))
      }
    }
  }

  # Walk <Body>
  body <- xml_find_first(root, "./Body")
  if (!inherits(body, "xml_missing")) {
    cur_heading <- NA_character_
    for (el in xml_children(body)) {
      nm <- xml_name(el)
      if (nm == "Heading") {
        lbl <- clean_legislative_text(xml_text(xml_find_first(el, "./Label")))
        ttxt <- clean_legislative_text(xml_text(xml_find_first(el, "./TitleText")))
        cur_heading <- paste(na.omit(c(
          if (!is.na(lbl) && nzchar(lbl)) lbl else NULL,
          if (!is.na(ttxt) && nzchar(ttxt)) ttxt else NULL
        )), collapse = " - ")
        # Skip editorial / transitional / amending sections
        if (grepl("^(RELATED PROVISIONS|AMENDMENTS NOT IN FORCE|TRANSITIONAL PROVISIONS|COMING INTO FORCE|CONSEQUENTIAL AMENDMENTS|COORDINATING AMENDMENTS|CONDITIONAL AMENDMENTS)$", ttxt, ignore.case = TRUE)) {
          break
        }
      } else if (nm == "Section") {
        sec_lbl <- clean_legislative_text(xml_text(xml_find_first(el, "./Label")))
        if (is.na(sec_lbl) || !nzchar(sec_lbl)) sec_lbl <- "Unnumbered"
        marg <- clean_legislative_text(xml_text(xml_find_first(el, "./MarginalNote")))
        heading <- if (!is.na(marg) && nzchar(marg)) marg else cur_heading
        walk_clause_children(el, section_id = sec_lbl, heading = heading,
                             section_heading = cur_heading, default_type = "section_chapeau")
      }
    }
  }

  # Walk <Schedule> blocks (skip schedules named "Amendments" or similar)
  schedules <- xml_find_all(root, "./Schedule")
  for (sch in schedules) {
    sch_lbl <- clean_legislative_text(xml_text(xml_find_first(sch, "./ScheduleFormHeading/Label")))
    sch_title <- clean_legislative_text(xml_text(xml_find_first(sch, "./ScheduleFormHeading/TitleText")))
    if (is.na(sch_lbl) || !nzchar(sch_lbl)) sch_lbl <- "Schedule"
    sch_head <- paste(na.omit(c(sch_lbl, sch_title)), collapse = " - ")

    # Skip editorial/related provisions schedules
    if (!is.na(sch_title) && grepl("^(Amendments|Related Provisions|Transitional)", sch_title, ignore.case = TRUE)) {
      next
    }

    # Check if schedule contains <Section>, <Provision>, <List>, or <TableGroup>
    walk_schedule <- function(node, cur_subhead = sch_head) {
      for (ch in xml_children(node)) {
        nm <- xml_name(ch)
        if (nm %in% c("ScheduleFormHeading", "HistoricalNote", "Footnote", "Repealed")) next
        if (nm == "Heading") {
          ht <- clean_legislative_text(xml_text(xml_find_first(ch, "./TitleText")))
          if (!is.na(ht) && nzchar(ht)) cur_subhead <- paste(sch_lbl, ht, sep = " - ")
        } else if (nm == "Section") {
          sec_lbl <- clean_legislative_text(xml_text(xml_find_first(ch, "./Label")))
          sec_id <- paste0(sch_lbl, "-", ifelse(is.na(sec_lbl) || !nzchar(sec_lbl), "Item", sec_lbl))
          marg <- clean_legislative_text(xml_text(xml_find_first(ch, "./MarginalNote")))
          eff_head <- if (!is.na(marg) && nzchar(marg)) marg else cur_subhead
          walk_clause_children(ch, section_id = sec_id, heading = eff_head,
                               section_heading = cur_subhead, default_type = "schedule_item")
        } else if (nm == "Provision") {
          p_lbl <- clean_legislative_text(xml_text(xml_find_first(ch, "./Label")))
          sec_id <- if (!is.na(p_lbl) && nzchar(p_lbl)) paste0(sch_lbl, "-", p_lbl) else sch_lbl
          walk_clause_children(ch, section_id = sec_id, heading = cur_subhead,
                               section_heading = cur_subhead, default_type = "schedule_item")
        } else if (nm == "List") {
          for (it in xml_find_all(ch, ".//Item")) {
            it_lbl <- clean_legislative_text(xml_text(xml_find_first(it, "./Label")))
            it_txt <- fed_clean_node_text(xml_find_first(it, "./Text"))
            sec_id <- if (!is.na(it_lbl) && nzchar(it_lbl)) paste0(sch_lbl, "-", it_lbl) else sch_lbl
            add_para(sec_id, cur_subhead, it_txt, paragraph_lbl = it_lbl,
                     element_type = "schedule_item", section_heading = cur_subhead,
                     lims_id = get_lims_attr(it, "id"))
          }
        } else if (nm == "TableGroup") {
          cap <- clean_legislative_text(xml_text(xml_find_first(ch, "./Caption")))
          t_title <- clean_legislative_text(xml_text(xml_find_first(ch, "./table/title")))
          tbl_head <- paste(na.omit(c(sch_lbl, cap, t_title)), collapse = " - ")
          rows <- xml_find_all(ch, ".//tbody/row")
          if (length(rows) > 0) {
            row_texts <- clean_legislative_text(xml_text(rows))
            row_ids <- xml_attr(rows, "id")
            keep <- !is.na(row_texts) & nzchar(row_texts) & !grepl("^\\[Repealed\\b", row_texts, ignore.case = TRUE)
            if (any(keep)) {
              t_idx <<- t_idx + 1L
              table_chunks[[t_idx]] <<- data.table(
                legislation_id = as.integer(legislation_id),
                Section = sch_lbl,
                Heading = tbl_head,
                Paragraph = row_texts[keep],
                subsection_label = NA_character_,
                paragraph_label = NA_character_,
                subparagraph_label = NA_character_,
                element_type = "schedule_item",
                section_heading = cur_subhead,
                lims_id = ifelse(is.na(row_ids[keep]) | !nzchar(row_ids[keep]), NA_character_, row_ids[keep]),
                inforce_start_date = NA_character_,
                last_amended_date = NA_character_
              )
            }
          }
        } else if (nm %in% c("Group", "RegulationPiece", "Order")) {
          walk_schedule(ch, cur_subhead)
        }
      }
    }
    walk_schedule(sch, sch_head)
  }

  base_dt <- if (length(para_rows) > 0) rbindlist(para_rows) else data.table(
    legislation_id = integer(), Section = character(), Heading = character(),
    Paragraph = character(), subsection_label = character(), paragraph_label = character(),
    subparagraph_label = character(), element_type = character(), section_heading = character(),
    lims_id = character(), inforce_start_date = character(), last_amended_date = character()
  )
  paragraphs_dt <- if (length(table_chunks) > 0) {
    rbindlist(c(list(base_dt), table_chunks), fill = TRUE)
  } else {
    base_dt
  }

  defs_dt <- if (length(def_rows) > 0) rbindlist(def_rows) else data.table(
    legislation_id = integer(), Section = character(), defined_term = character(),
    definition_text = character(), lims_id = character()
  )

  list(paragraphs = paragraphs_dt, definitions = defs_dt)
}
