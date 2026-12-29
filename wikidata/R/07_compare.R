# Step 7: compare the register with Wikidata and give every disclosure a reconciliation status.
#
# Usage (from the project root):
#   Rscript wikidata/R/07_compare.R
#
# Reads  wikidata/data/history.csv (step 4), wikidata/mapping/*.csv (step 5, your matches),
#        wikidata/data/wikidata/*.csv (step 6)
# Writes
#   wikidata/data/reconciliation.csv          one row per disclosure, with status and matching statements
#   wikidata/data/wikidata_only.csv           statements on Wikidata for matched persons that match no disclosure
#   wikidata/data/reconciliation_persons.csv  counts per person and status (for an overview page)
#
# A disclosure is "on Wikidata" when one of the person's statements (from step 6), of a property
# that fits the section (WD$section_props: e.g. §9 only owner of / owned by), has the
# organisation's Q-id (or the body's Q-id) as its value, or in a linking qualifier such as
# "of" (P642). Statements that cite the register (stated in = WD$register_qid, or a reference
# URL matching WD$register_url_patterns) are told apart from other sources.
#
# Status codes (status_label_nb / status_label_en are the texts for the web page):
#   on_wikidata_register_ref  on Wikidata, citing the register
#   on_wikidata_other_source  on Wikidata from another source (add a reference rather than a new statement)
#   ended_still_open          gone from the register, but the Wikidata statement has no end time
#   not_on_wikidata           everything matched, statement missing (ready to import)
#   org_not_matched           organisation not matched yet (unreviewed / needs_review)
#   org_no_item               organisation checked: no Wikidata item
#   person_not_matched        person not matched yet
#   no_organisation           the disclosure names no organisation (e.g. "Fylkestingsrepresentant")
#   indirect_holding          shares held through a company (§9 held_via); not compared directly
#   skipped                   person or organisation set to skip in the mapping files

source(file.path("wikidata", "R", "config.R"))

LABELS <- data.table(
  status = c("on_wikidata_register_ref", "on_wikidata_other_source", "ended_still_open", "not_on_wikidata",
             "org_not_matched", "org_no_item", "person_not_matched", "no_organisation",
             "indirect_holding", "skipped", "wikidata_only"),
  status_label_nb = c("På Wikidata, med registeret som kilde", "På Wikidata, annen kilde",
                      "Avsluttet i registeret, fortsatt åpen på Wikidata", "Ikke på Wikidata",
                      "Organisasjonen er ikke koblet ennå", "Organisasjonen finnes ikke på Wikidata",
                      "Personen er ikke koblet ennå", "Ingen organisasjon oppgitt",
                      "Eid gjennom selskap", "Utelatt", "På Wikidata, ikke i registeret"),
  status_label_en = c("On Wikidata, citing the register", "On Wikidata, other source",
                      "Ended in the register, still open on Wikidata", "Not on Wikidata",
                      "Organisation not matched yet", "Organisation has no Wikidata item",
                      "Person not matched yet", "No organisation named",
                      "Held through a company", "Skipped", "On Wikidata, not in the register"))

read_map <- function(name) {
  path <- file.path(WD$mapping_dir, paste0(name, ".csv"))
  if (!file.exists(path)) stop("Missing ", path, ". Run 05_mapping.R first.")
  m <- fread(path, encoding = "UTF-8", colClasses = "character", na.strings = NULL)
  m[, eff := effective_status(m)]
  m[eff != "matched", qid := NA_character_]
  m
}

hist <- fread(WD$history_csv, encoding = "UTF-8", colClasses = "character")
persons <- read_map("persons")
orgs    <- read_map("orgs")
bodies  <- read_map("bodies")

wd_dir <- file.path(WD$data_dir, "wikidata")
have_wd <- file.exists(file.path(wd_dir, "statements.csv"))
if (have_wd) {
  st  <- fread(file.path(wd_dir, "statements.csv"), encoding = "UTF-8", colClasses = "character")
  ql  <- fread(file.path(wd_dir, "qualifiers.csv"), encoding = "UTF-8", colClasses = "character")
  rf  <- fread(file.path(wd_dir, "references.csv"), encoding = "UTF-8", colClasses = "character")
  meta <- fromJSON(file.path(wd_dir, "fetched.json"))
  cat(sprintf("Wikidata snapshot from %s\n", meta$fetched_at))
} else {
  cat("No Wikidata snapshot yet (run 06_fetch_wikidata.R): statuses only reflect the mapping files.\n")
  st <- data.table(statement_id = character(), person_qid = character(), direction = character(),
                   property = character(), item = character(), value = character(),
                   item_label = character(), rank = character())
  ql <- data.table(statement_id = character(), qualifier = character(), value = character(), value_label = character())
  rf <- data.table(statement_id = character(), ref_id = character(), ref_property = character(), value = character())
}
st <- st[rank != "Deprecated"]

# ---- per statement: which Q-ids does it point to, does it cite the register, is it ended ----
links <- rbind(st[!is.na(item) & nzchar(item), .(statement_id, target = item)],
               ql[qualifier %in% WD$wd_link_qualifiers & grepl("^Q[0-9]+$", value),
                  .(statement_id, target = value)])
cites <- rf[(ref_property == "P248" & nzchar(WD$register_qid) & value == WD$register_qid) |
            (ref_property == "P854" & grepl(paste(WD$register_url_patterns, collapse = "|"), value, ignore.case = TRUE)),
            unique(statement_id)]
ended <- ql[qualifier %in% WD$wd_end_qualifiers, unique(statement_id)]
st[, `:=`(cites_register = statement_id %in% cites, has_end = statement_id %in% ended)]
person_links <- merge(links, st[, .(statement_id, person_qid, property, cites_register, has_end)],
                      by = "statement_id")

# ---- per disclosure ------------------------------------------------------------------------
rec <- copy(hist)
rec[, `:=`(org_key = norm_text(organisation), body_key = norm_text(body))]
rec <- merge(rec, persons[, .(person, person_qid = qid, person_eff = eff)], by = "person", all.x = TRUE)
rec <- merge(rec, orgs[, .(org_key, org_qid = qid, org_eff = eff)], by = "org_key", all.x = TRUE)
rec <- merge(rec, bodies[, .(org_key, body_key, body_qid = qid)], by = c("org_key", "body_key"), all.x = TRUE)
rec[is.na(person_eff), person_eff := "unreviewed"]
rec[is.na(org_eff), org_eff := "unreviewed"]

# Matching statements: same person, pointing at the organisation or body
cand <- rbind(
  merge(rec[!is.na(person_qid) & !is.na(org_qid), .(disclosure_id, person_qid, target = org_qid)],
        person_links, by = c("person_qid", "target")),
  merge(rec[!is.na(person_qid) & !is.na(body_qid), .(disclosure_id, person_qid, target = body_qid)],
        person_links, by = c("person_qid", "target")))
cand <- merge(cand, rec[, .(disclosure_id, section)], by = "disclosure_id")
sp <- rbindlist(lapply(names(WD$section_props), function(s) data.table(section = s, property = WD$section_props[[s]])))
cand <- merge(cand, sp, by = c("section", "property"))   # relation type must fit the section
cand <- unique(cand, by = c("disclosure_id", "statement_id"))
agg <- cand[, .(wd_statements = paste(statement_id, collapse = ";"),
                wd_properties = paste(sort(unique(property)), collapse = ";"),
                any_cites = any(cites_register), all_open = !any(has_end)), by = disclosure_id]
rec <- merge(rec, agg, by = "disclosure_id", all.x = TRUE)

rec[, status := fcase(
  person_eff == "skip" | org_eff == "skip",                   "skipped",
  person_eff != "matched",                                    "person_not_matched",
  !is.na(held_via) & nzchar(held_via),                        "indirect_holding",
  !nzchar(org_key),                                           "no_organisation",
  org_eff == "no_item",                                       "org_no_item",
  org_eff != "matched",                                       "org_not_matched",
  is.na(wd_statements),                                       "not_on_wikidata",
  register_status == "removed" & all_open %in% TRUE,          "ended_still_open",
  any_cites %in% TRUE,                                        "on_wikidata_register_ref",
  default =                                                   "on_wikidata_other_source")]
rec <- merge(rec, LABELS, by = "status", all.x = TRUE)

out <- rec[, .(disclosure_id, person, person_qid, section, role, body, organisation, org_qid, body_qid,
               held_via, register_status, first_seen, last_seen, next_snapshot,
               status, status_label_nb, status_label_en, wd_statements, wd_properties, source_text)]
setorder(out, person, section, -last_seen, organisation)
fwrite(out, WD$recon_csv)

# ---- statements on Wikidata that match no disclosure ---------------------------------------
used <- unique(unlist(strsplit(na.omit(out$wd_statements), ";")))
# P39 positions without a linking qualifier (e.g. member of the Storting) are not register material.
only <- st[!statement_id %in% used & (property != "P39" | statement_id %in%
             ql[qualifier %in% WD$wd_link_qualifiers, statement_id])]
iso_date <- function(x) ifelse(grepl("^[+-]?[0-9]{4}", x), x, NA_character_)
starts <- ql[qualifier == "P580", .(start = iso_date(value)[1]), by = statement_id]
ends   <- ql[qualifier %in% WD$wd_end_qualifiers,
             .(end = iso_date(value[order(match(qualifier, WD$wd_end_qualifiers))])[1]),
             by = statement_id]
link_q <- ql[qualifier %in% WD$wd_link_qualifiers & grepl("^Q[0-9]+$", value),
             .(org_qid = value[order(match(qualifier, WD$wd_link_qualifiers))][1],
               org_label = value_label[order(match(qualifier, WD$wd_link_qualifiers))][1]),
             by = statement_id]
only <- merge(merge(merge(only, starts, by = "statement_id", all.x = TRUE),
                    ends, by = "statement_id", all.x = TRUE),
              link_q, by = "statement_id", all.x = TRUE)
pmap <- persons[!is.na(qid), .(person = paste(person, collapse = " | ")), by = .(person_qid = qid)]
only <- merge(only, pmap, by = "person_qid", all.x = TRUE)
only[, `:=`(status = "wikidata_only",
            status_label_nb = LABELS[status == "wikidata_only", status_label_nb],
            status_label_en = LABELS[status == "wikidata_only", status_label_en])]
only <- only[, .(person, person_qid, statement_id, direction, property, item, item_label,
                 org_qid, org_label, value,
                 start, end = get("end"), cites_register, status, status_label_nb, status_label_en)]
setorder(only, person_qid, property)
fwrite(only, WD$wd_only_csv)

# ---- per person overview -------------------------------------------------------------------
all_status <- rbind(out[, .(person, person_qid, status)],
                    only[, .(person = person, person_qid, status)])
per <- dcast(all_status, person + person_qid ~ status, fun.aggregate = length, value.var = "status")
# people with nothing to register still get a row
per <- merge(persons[, .(person, person_qid = qid)], per, by = c("person", "person_qid"), all.x = TRUE)
for (s in setdiff(LABELS$status, names(per))) per[, (s) := 0L]
for (s in LABELS$status) per[is.na(get(s)), (s) := 0L]
setcolorder(per, c("person", "person_qid", LABELS$status))
fwrite(per[order(person)], WD$recon_persons_csv)

cat(sprintf("Disclosures: %d\n", nrow(out)))
print(out[, .N, by = .(status, status_label_en)][order(-N)], row.names = FALSE)
cat(sprintf("Statements on Wikidata not matching any disclosure: %d\n", nrow(only)))
cat(sprintf("Wrote %s, %s and %s\n", WD$recon_csv, WD$wd_only_csv, WD$recon_persons_csv))
