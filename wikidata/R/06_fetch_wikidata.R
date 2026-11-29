# Step 6: fetch what Wikidata already says about the matched persons.
#
# Usage (from the project root):
#   Rscript wikidata/R/06_fetch_wikidata.R
#
# For every person with a Q-id in wikidata/mapping/persons.csv, fetches the statements that can
# correspond to register disclosures, in both directions:
#   on the person  (e.g. position held P39, employer P108, member of P463, owner of P1830)
#   on other items pointing to the person (e.g. board member P3320, owned by P127, chairperson P488)
# with all qualifiers and the references' stated in (P248), reference URL (P854), retrieved (P813)
# and publication date (P577). The property lists are in WD$wd_props_out / WD$wd_props_in (config.R).
#
# Writes a snapshot to wikidata/data/wikidata/ (overwritten each run; commit it to keep history):
#   statements.csv  one row per statement (statement_id, person_qid, direction, property, item, value)
#   qualifiers.csv  statement_id, qualifier, value
#   references.csv  statement_id, ref_id, ref_property, value
#   persons.csv     person_qid, label, description
#   fetched.json    when, how many persons, which properties
#
# Uses the public query service (query.wikidata.org) with a few queries of 100 persons each.

source(file.path("wikidata", "R", "config.R"))
suppressPackageStartupMessages(library(httr2))

persons <- fread(file.path(WD$mapping_dir, "persons.csv"), encoding = "UTF-8", colClasses = "character", na.strings = NULL)
qids <- sort(unique(persons[effective_status(persons) == "matched", qid]))
if (length(qids) == 0) stop("No matched persons in wikidata/mapping/persons.csv yet.")
out_dir <- file.path(WD$data_dir, "wikidata")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

ENTITY <- "http://www.wikidata.org/entity/"
strip_uri <- function(x) {
  x <- sub("^http://www.wikidata.org/entity/statement/", "", x)
  x <- sub("^http://www.wikidata.org/reference/", "", x)
  sub("^http://www.wikidata.org/(entity|prop/direct|prop/qualifier|prop/reference)/", "", x)
}

sparql <- function(query) {
  for (attempt in 1:4) {
    resp <- request(WD$wdqs_endpoint) |>
      req_headers(Accept = "application/sparql-results+json",
                  `User-Agent` = WD$user_agent) |>
      req_body_form(query = query) |>
      req_timeout(120) |>
      req_error(is_error = function(r) FALSE) |>
      req_perform()
    st <- resp_status(resp)
    if (st == 200) break
    if (st %in% c(429, 500, 502, 503, 504)) {
      wait <- suppressWarnings(as.numeric(resp_header(resp, "Retry-After"))) %||% (15 * attempt)
      if (is.na(wait)) wait <- 15 * attempt
      cat(sprintf("  query service answered %d, waiting %ds\n", st, wait)); Sys.sleep(wait); next
    }
    stop("Query failed (HTTP ", st, "): ", substr(resp_body_string(resp), 1, 500))
  }
  if (st != 200) stop("Query service kept failing (HTTP ", st, ")")
  res <- fromJSON(resp_body_string(resp), simplifyVector = FALSE)
  vars <- unlist(res$head$vars)
  rows <- res$results$bindings
  if (length(rows) == 0) return(as.data.table(setNames(replicate(length(vars), character(), simplify = FALSE), vars)))
  rbindlist(lapply(rows, function(b) lapply(setNames(vars, vars), function(v) b[[v]]$value %||% NA_character_)))
}

values <- function(prefix, ids) paste0(prefix, ids, collapse = " ")

# One query shape per direction; {ps} pattern differs.
q_statements <- function(ids, props, direction) {
  pattern <- if (direction == "out") "?person ?p ?st . ?st ?ps ?value ."
             else "?item ?p ?st . ?st ?ps ?person . BIND(?item AS ?value)"
  sprintf('SELECT ?person ?prop ?st ?value ?valueLabel ?rank ?qprop ?qval ?qvalLabel WHERE {
  VALUES ?person { %s }
  VALUES ?prop { %s }
  ?prop wikibase:claim ?p ; wikibase:statementProperty ?ps .
  %s
  ?st wikibase:rank ?rank .
  OPTIONAL { ?st ?pq ?qval . ?qprop wikibase:qualifier ?pq . }
  SERVICE wikibase:label { bd:serviceParam wikibase:language "nb,nn,en". }
}', values("wd:", ids), values("wd:", props), pattern)
}

q_references <- function(ids, props, direction) {
  pattern <- if (direction == "out") "?person ?p ?st ." else "?item ?p ?st . ?st ?ps ?person ."
  sprintf('SELECT ?st ?ref ?refprop ?refval WHERE {
  VALUES ?person { %s }
  VALUES ?prop { %s }
  VALUES ?refprop { wd:P248 wd:P854 wd:P813 wd:P577 }
  ?prop wikibase:claim ?p ; wikibase:statementProperty ?ps .
  %s
  ?st prov:wasDerivedFrom ?ref .
  ?refprop wikibase:reference ?pr .
  ?ref ?pr ?refval .
}', values("wd:", ids), values("wd:", props), pattern)
}

q_persons <- function(ids) {
  sprintf('SELECT ?person ?personLabel ?personDescription WHERE {
  VALUES ?person { %s }
  SERVICE wikibase:label { bd:serviceParam wikibase:language "nb,nn,en". }
}', values("wd:", ids))
}

batches <- split(qids, ceiling(seq_along(qids) / 100))
st_rows <- list(); ref_rows <- list(); per_rows <- list()
for (bi in seq_along(batches)) {
  ids <- batches[[bi]]
  cat(sprintf("Batch %d/%d (%d persons)\n", bi, length(batches), length(ids)))
  for (dir in c("out", "in")) {
    props <- if (dir == "out") WD$wd_props_out else WD$wd_props_in
    s <- sparql(q_statements(ids, props, dir)); s[, direction := dir]
    st_rows[[length(st_rows) + 1]] <- s
    Sys.sleep(1)
    r <- sparql(q_references(ids, props, dir))
    ref_rows[[length(ref_rows) + 1]] <- r
    Sys.sleep(1)
  }
  per_rows[[bi]] <- sparql(q_persons(ids))
}

raw <- rbindlist(st_rows, fill = TRUE)
for (col in c("person", "prop", "st", "value", "rank", "qprop", "qval")) {
  if (col %in% names(raw)) raw[, (col) := strip_uri(get(col))]
}
statements <- unique(raw[, .(statement_id = st, person_qid = person, direction, property = prop,
                             item = fifelse(grepl("^Q[0-9]+$", value), value, NA_character_),
                             value = fifelse(grepl("^Q[0-9]+$", value), NA_character_, value),
                             item_label = valueLabel, rank = sub("^.*#", "", rank))])
statements[, rank := sub("Rank$", "", rank)]
qualifiers <- unique(raw[!is.na(qprop), .(statement_id = st, qualifier = qprop,
                                          value = qval, value_label = qvalLabel)])
qualifiers[value_label == value, value_label := NA]

refs <- rbindlist(ref_rows, fill = TRUE)
if (nrow(refs)) {
  references <- unique(refs[, .(statement_id = strip_uri(st), ref_id = strip_uri(ref),
                                ref_property = strip_uri(refprop), value = strip_uri(refval))])
} else {
  references <- data.table(statement_id = character(), ref_id = character(), ref_property = character(), value = character())
}

pers <- rbindlist(per_rows, fill = TRUE)
pers <- pers[, .(person_qid = strip_uri(person), label = personLabel,
                 description = if ("personDescription" %in% names(pers)) personDescription else NA_character_)]

setorder(statements, person_qid, property, statement_id)
fwrite(statements, file.path(out_dir, "statements.csv"))
fwrite(qualifiers[order(statement_id, qualifier)], file.path(out_dir, "qualifiers.csv"))
fwrite(references[order(statement_id, ref_id, ref_property)], file.path(out_dir, "references.csv"))
fwrite(pers[order(person_qid)], file.path(out_dir, "persons.csv"))
write_json(list(fetched_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), n_persons = length(qids),
                props_out = WD$wd_props_out, props_in = WD$wd_props_in),
           file.path(out_dir, "fetched.json"), auto_unbox = TRUE, pretty = TRUE)

missing <- setdiff(qids, pers$person_qid)
cat(sprintf("Persons: %d, statements: %d (%d with a reference to the register), qualifiers: %d\n",
            length(qids), nrow(statements),
            uniqueN(references[ref_property == "P248" & value == WD$register_qid, statement_id]),
            nrow(qualifiers)))
if (length(missing)) cat("Q-ids not found on Wikidata (deleted or merged?):", paste(missing, collapse = " "), "\n")
cat(sprintf("Wrote %s\n", out_dir))
