# Wikidata reconciliation pages for the website. Sourced by generate_book.R.
#
#   wd <- wd_book_data()                  # NULL if step 7 has not been run (pages are then left out)
#   wd_person_section(person, wd)         # markdown for the "Wikidata" section of a politician page
#   wd_overview_page(wd, politician_meta, output_dir)   # writes the overview page, returns its path
#
# Reads only the files written by steps 6 and 7 (wikidata/data/...), so the website does not
# query Wikidata itself. These files must be committed for the GitHub Actions build to see them.

wd_book_data <- function(data_dir = file.path("wikidata", "data")) {
  rec_file <- file.path(data_dir, "reconciliation.csv")
  if (!file.exists(rec_file)) return(NULL)
  rd <- function(f) {
    p <- file.path(data_dir, f)
    if (file.exists(p)) data.table::fread(p, encoding = "UTF-8", colClasses = "character") else NULL
  }
  wd <- list(
    rec      = rd("reconciliation.csv"),
    only     = rd("wikidata_only.csv"),
    persons  = rd("reconciliation_persons.csv"),
    labels   = rd(file.path("wikidata", "persons.csv")),
    fetched  = NA_character_,
    first_snapshot = NA_character_
  )
  meta <- file.path(data_dir, "wikidata", "fetched.json")
  if (file.exists(meta)) {   # read without jsonlite, so the website build needs no extra package
    m <- regmatches(readLines(meta, warn = FALSE), regexpr('"fetched_at": *"[0-9-]{10}', readLines(meta, warn = FALSE)))
    if (length(m)) wd$fetched <- sub('.*"', "", m[1])
  }
  blocks <- rd("blocks.csv")
  if (!is.null(blocks)) wd$first_snapshot <- min(blocks$date)
  wd
}

# ---- small helpers -------------------------------------------------------------------------
.wd_esc <- function(x) {
  x <- ifelse(is.na(x), "", x)
  x <- gsub("|", "\\|", x, fixed = TRUE)
  x <- gsub("$", "\\$", x, fixed = TRUE)
  gsub("\n", " ", x, fixed = TRUE)
}
.wd_item_link <- function(label, qid) {
  ifelse(!is.na(qid) & nzchar(qid),
         sprintf("[%s](https://www.wikidata.org/wiki/%s)", .wd_esc(label), qid), .wd_esc(label))
}
# WDQS statement ids look like Q42-F078E5B3-...; on Wikidata the anchor is Q42$F078E5B3-...
.wd_statement_url <- function(sid) {
  page <- sub("-.*$", "", sid)
  sprintf("https://www.wikidata.org/wiki/%s#%s", page, sub("-", "%24", sid, fixed = TRUE))
}
.wd_period <- function(first, last, status) {
  ifelse(status == "current", sprintf("%s – now", first), sprintf("%s – %s", first, last))
}
.wd_relation <- function(property, direction) {
  out <- c(P39 = "position held", P108 = "employer", P463 = "member of", P1830 = "owner of")
  inn <- c(P3320 = "board member of", P127 = "owner of", P488 = "chairperson of",
           P1037 = "director/manager of", P169 = "chief executive officer of", P2828 = "corporate officer of")
  lab <- ifelse(direction == "out", out[property], inn[property])
  ifelse(is.na(lab), property, lab)
}
.wd_status_order <- c("ended_still_open", "not_on_wikidata", "on_wikidata_other_source",
                      "on_wikidata_register_ref", "org_not_matched", "org_no_item",
                      "indirect_holding", "no_organisation", "skipped", "person_not_matched")

# ---- per politician ------------------------------------------------------------------------
wd_person_section <- function(person, wd) {
  if (is.null(wd)) return("")
  this <- person   # (inside data.table [ ], `person` would mean the column)
  rec <- wd$rec[wd$rec$person == this, ]
  pr <- wd$persons[wd$persons$person == this, ]
  qid <- if (nrow(pr)) pr$person_qid[1] else ""
  out <- "## Wikidata {#wikidata}\n\n"

  if (is.na(qid) || !nzchar(qid)) {
    return(paste0(out, "This person has not been matched to a Wikidata item yet, so the register ",
                  "can't be compared with Wikidata. See [Wikidata reconciliation](../indexes/wikidata.html).\n\n"))
  }
  lab <- if (!is.null(wd$labels) && qid %in% wd$labels$person_qid) wd$labels$label[match(qid, wd$labels$person_qid)] else qid
  out <- paste0(out, sprintf("Wikidata item: %s (%s)", .wd_item_link(lab, qid), qid))
  if (!is.na(wd$fetched)) out <- paste0(out, sprintf(". Wikidata data fetched %s", wd$fetched))
  out <- paste0(out, ". See [Wikidata reconciliation](../indexes/wikidata.html) for what the statuses mean.\n\n")

  if (nrow(rec) == 0) {
    out <- paste0(out, "No registered interests in the sections compared with Wikidata.\n\n")
  } else {
    rec <- data.table::copy(rec)
    rec[, ord := match(status, .wd_status_order)]
    data.table::setorder(rec, section, -register_status, ord, organisation)
    role_txt <- ifelse(!is.na(rec$body) & nzchar(rec$body), paste0(rec$role, " (", rec$body, ")"), rec$role)
    org_txt <- .wd_item_link(rec$organisation, ifelse(is.na(rec$body_qid) | !nzchar(rec$body_qid), rec$org_qid, rec$body_qid))
    org_txt <- ifelse(!is.na(rec$held_via) & nzchar(rec$held_via),
                      paste0(org_txt, " (through ", .wd_esc(rec$held_via), ")"), org_txt)
    status_txt <- vapply(seq_len(nrow(rec)), function(i) {
      s <- .wd_esc(rec$status_label_en[i])
      ids <- if (is.na(rec$wd_statements[i]) || !nzchar(rec$wd_statements[i])) character() else
        strsplit(rec$wd_statements[i], ";", fixed = TRUE)[[1]]
      if (length(ids)) s <- paste0(s, " (", paste(sprintf("[statement](%s)", .wd_statement_url(ids)), collapse = ", "), ")")
      s
    }, "")
    out <- paste0(out,
      "| Section | Role | Organisation | In the register | Wikidata |\n",
      "|---|---|---|---|---|\n",
      paste(sprintf("| %s | %s | %s | %s | %s |", rec$section, .wd_esc(role_txt), org_txt,
                    .wd_period(rec$first_seen, rec$last_seen, rec$register_status), status_txt),
            collapse = "\n"),
      "\n\n")
  }

  this_q <- qid
  only <- if (is.null(wd$only)) NULL else wd$only[wd$only$person_qid == this_q, ]
  if (!is.null(only) && nrow(only)) {
    fmt_d <- function(x) ifelse(!is.na(x) & grepl("^[+-]?[0-9]{4}", x), substr(sub("^\\+", "", x), 1, 10), "")
    s_d <- fmt_d(only$start)
    e_d <- fmt_d(only$end)
    when <- ifelse(nzchar(s_d) & nzchar(e_d), sprintf(" (%s – %s)", s_d, e_d),
            ifelse(nzchar(s_d), sprintf(" (from %s)", s_d),
            ifelse(nzchar(e_d), sprintf(" (until %s)", e_d), "")))
    org_part <- if ("org_qid" %in% names(only)) {
      has_org <- !is.na(only$org_qid) & nzchar(only$org_qid)
      ol <- ifelse(!is.na(only$org_label) & nzchar(only$org_label), only$org_label, only$org_qid)
      ifelse(has_org, paste0(" (", .wd_item_link(ol, only$org_qid), ")"), "")
    } else rep("", nrow(only))
    out <- paste0(out, "### On Wikidata, not in the register\n\n",
      sprintf("These statements on Wikidata match nothing in the register. The register covers only some kinds of interests, and this site only has snapshots from %s, so this is not a list of interests that should have been registered.\n\n",
              if (is.na(wd$first_snapshot)) "a limited period" else wd$first_snapshot),
      paste(sprintf("- %s %s%s%s ([statement](%s))", .wd_relation(only$property, only$direction),
                    .wd_item_link(ifelse(is.na(only$item_label) | !nzchar(only$item_label), only$item, only$item_label), only$item),
                    org_part, when, .wd_statement_url(only$statement_id)), collapse = "\n"),
      "\n\n")
  }
  out
}

# ---- overview page -------------------------------------------------------------------------
wd_overview_page <- function(wd, politician_meta, output_dir) {
  if (is.null(wd)) return(NULL)
  rec <- wd$rec; per <- data.table::copy(wd$persons)
  n_pers <- nrow(per); n_matched <- sum(!is.na(per$person_qid) & nzchar(per$person_qid))
  html <- setNames(sub("\\.qmd$", ".html", basename(politician_meta$filename)), politician_meta$full_name)

  totals <- rec[, .N, by = .(status, status_label_en)]
  totals[, ord := match(status, .wd_status_order)]
  data.table::setorder(totals, ord)
  n_only <- if (is.null(wd$only)) 0L else nrow(wd$only)

  cnt <- function(cols) { cols <- intersect(cols, names(per)); if (!length(cols)) return(rep(0L, nrow(per))); rowSums(per[, lapply(.SD, as.integer), .SDcols = cols]) }
  per[, on_wd := cnt(c("on_wikidata_register_ref", "on_wikidata_other_source"))]
  per[, missing := cnt("not_on_wikidata")]
  per[, ended_open := cnt("ended_still_open")]
  per[, org_open := cnt(c("org_not_matched"))]
  per[, wd_only := cnt("wikidata_only")]
  data.table::setorder(per, person)
  link <- ifelse(per$person %in% names(html),
                 sprintf("[%s](../politicians/%s#wikidata)", .wd_esc(per$person), html[per$person]), .wd_esc(per$person))
  item <- ifelse(!is.na(per$person_qid) & nzchar(per$person_qid),
                 sprintf("[%s](https://www.wikidata.org/wiki/%s)", per$person_qid, per$person_qid), "–")

  content <- paste0(
    "# Wikidata reconciliation\n\n",
    "This page compares the register with [Wikidata](https://www.wikidata.org/), in both directions: ",
    "which registered interests are also on Wikidata, and what Wikidata says about the representatives ",
    "that is not in the register. It is work in progress: people and organisations are matched to ",
    "Wikidata items by hand, and interests are extracted from the register text with a language model, ",
    "so errors can occur. When in doubt, check the register itself.\n\n",
    sprintf("Representatives matched to Wikidata: %d of %d.", n_matched, n_pers),
    if (!is.na(wd$fetched)) sprintf(" Wikidata data fetched %s.", wd$fetched) else "", "\n\n",
    "## Status of registered interests\n\n",
    "| Status | Interests |\n|---|---|\n",
    paste(sprintf("| %s | %d |", .wd_esc(totals$status_label_en), totals$N), collapse = "\n"), "\n",
    sprintf("| On Wikidata, not in the register | %d |\n\n", n_only),
    "What the statuses mean:\n\n",
    "- **On Wikidata, citing the register**: the relation is on Wikidata with the register as source.\n",
    "- **On Wikidata, other source**: the relation is on Wikidata, but not with the register as source.\n",
    "- **Ended in the register, still open on Wikidata**: the interest is gone from the register, but the Wikidata statement has no end date.\n",
    "- **Not on Wikidata**: person and organisation are on Wikidata, but the relation is not.\n",
    "- **Organisation not matched yet / has no Wikidata item**: the organisation still has to be matched, or has no item.\n",
    "- **Held through a company**: shares owned through a holding company; not compared directly.\n",
    "- **On Wikidata, not in the register**: a statement on Wikidata that matches nothing in the register. ",
    "The register covers only some kinds of interests",
    if (!is.na(wd$first_snapshot)) sprintf(", and this site only has snapshots from %s", wd$first_snapshot) else "",
    ", so this does not mean the interest should have been registered.\n\n",
    "## By representative\n\n",
    "| Representative | Wikidata | On Wikidata | Not on Wikidata | Ended, still open | Organisation not matched | Only on Wikidata |\n",
    "|---|---|---|---|---|---|---|\n",
    paste(sprintf("| %s | %s | %d | %d | %d | %d | %d |", link, item, per$on_wd, per$missing,
                  per$ended_open, per$org_open, per$wd_only), collapse = "\n"),
    "\n")
  path <- file.path(output_dir, "wikidata.qmd")
  writeLines(content, path, useBytes = TRUE)
  path
}
