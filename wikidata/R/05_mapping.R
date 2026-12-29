# Step 5: keep the mapping files up to date with new names. Matching itself is done by hand.
#
# Usage (from the project root):
#   Rscript wikidata/R/05_mapping.R
#
# Mapping files (your decisions; commit them):
#   wikidata/mapping/persons.csv  person (as in the PDFs)        -> qid
#   wikidata/mapping/orgs.csv     org_key (normalised name)      -> qid   (organisations and holding companies)
#   wikidata/mapping/bodies.csv   org_key + body_key             -> qid   (e.g. Moss kommune + kommunestyret)
#   wikidata/mapping/roles.csv    role_key (normalised role)     -> qid   (e.g. styremedlem -> board member)
#
# Columns: the key(s), a readable name, qid, status, note.
#   status: unreviewed (default) | matched | no_item | skip | needs_review
#   A valid qid counts as matched even if status is still "unreviewed"; set status = skip to
#   exclude a row whatever its qid.
#
# This script only ADDS rows for names it has not seen before. It never changes or removes
# your rows, so it is safe to run after every snapshot. Several PDF name strings may point to
# the same qid (name changes, different party/county in brackets).
#
# To help matching, it also writes wikidata/data/mapping_context_<file>.csv (regenerated each
# run): how often each name occurs, whether it is current, and an example source line.

source(file.path("wikidata", "R", "config.R"))

hist <- fread(WD$history_csv, encoding = "UTF-8", colClasses = "character")
blocks <- fread(WD$blocks_csv, encoding = "UTF-8", colClasses = "character")
dir.create(WD$mapping_dir, recursive = TRUE, showWarnings = FALSE)

STATUSES <- c("unreviewed", "matched", "no_item", "skip", "needs_review")

update_mapping <- function(name, keys, new) {
  # new: data.table with the key columns + label columns, one row per key
  path <- file.path(WD$mapping_dir, paste0(name, ".csv"))
  new <- unique(new, by = keys)
  if (file.exists(path)) {
    old <- fread(path, encoding = "UTF-8", colClasses = "character", na.strings = NULL)
    add <- new[!old, on = keys]
  } else {
    old <- NULL
    add <- new
  }
  add[, `:=`(qid = character(), status = character(), note = character())]
  if (nrow(add)) add[, `:=`(qid = "", status = "unreviewed", note = "")]
  out <- rbindlist(list(old, add), use.names = TRUE, fill = TRUE)
  for (col in c("qid", "status", "note")) out[is.na(get(col)), (col) := ""]
  setorderv(out, keys)
  fwrite(out, path)

  # checks (reported, never changed)
  bad_qid <- out[nzchar(qid) & !grepl("^Q[0-9]+$", qid)]
  bad_status <- out[nzchar(status) & !status %in% STATUSES]
  dup <- out[duplicated(out, by = keys)]
  eff <- effective_status(out)
  cat(sprintf("%-8s %5d rows (%d new): %s\n", name, nrow(out), nrow(add),
              paste(sprintf("%s %d", names(table(eff)), as.integer(table(eff))), collapse = ", ")))
  if (nrow(bad_qid))    cat("         invalid qid in rows:", paste(head(bad_qid[[keys[1]]], 5), collapse = " | "), "\n")
  if (nrow(bad_status)) cat("         unknown status in rows:", paste(head(bad_status[[keys[1]]], 5), collapse = " | "), "\n")
  if (nrow(dup))        cat("         duplicated keys:", paste(head(dup[[keys[1]]], 5), collapse = " | "), "\n")
  invisible(out)
}

# ---- persons: everyone in the register, also those with nothing to register ----------------
all_lines <- fread(WD$source_csv, encoding = "UTF-8", colClasses = "character", select = c("date", "person"))
pers <- all_lines[, .(first_seen = min(date), last_seen = max(date)), by = person]
update_mapping("persons", "person", pers[, .(person)])
fwrite(pers[order(person)], file.path(WD$data_dir, "mapping_context_persons.csv"))

# ---- organisations (incl. holding companies from §9) ---------------------------------------
orgs_long <- rbind(
  hist[!is.na(organisation) & nzchar(organisation),
       .(organisation, org_number = fifelse(grepl("^[0-9]{9}$", org_number), org_number, ""),
         person, section, register_status, source_text, as = "organisation")],
  hist[!is.na(held_via) & nzchar(held_via),
       .(organisation = held_via, org_number = "",
         person, section, register_status, source_text, as = "held_via")])
orgs_long[, org_key := norm_text(organisation)]
orgs_long <- orgs_long[nzchar(org_key)]
# Readable name: the most common spelling
org_names <- orgs_long[, .N, by = .(org_key, organisation)][order(org_key, -N)][, .SD[1], by = org_key]
orgs_map <- update_mapping("orgs", "org_key", org_names[, .(org_key, organisation)])
# Most common valid 9-digit org_number per org_key (if any)
org_nums <- orgs_long[nzchar(org_number), .N, by = .(org_key, org_number)][order(org_key, -N)][, .(org_number = org_number[1]), by = org_key]
org_ctx <- orgs_long[, .(organisation = organisation[1], org_core = norm_org_core(organisation[1]),
                         n_disclosures = .N,
                         n_current = sum(register_status == "current"), n_persons = uniqueN(person),
                         sections = paste(sort(unique(section)), collapse = " "),
                         example = source_text[1]), by = org_key]
org_ctx <- merge(org_ctx, org_nums, by = "org_key", all.x = TRUE)
org_ctx[is.na(org_number), org_number := ""]
setcolorder(org_ctx, c("org_key", "organisation", "org_core", "org_number", "n_disclosures", "n_current", "n_persons", "sections", "example"))
fwrite(org_ctx[order(-n_disclosures)],
       file.path(WD$data_dir, "mapping_context_orgs.csv"))

# ---- bodies inside organisations -----------------------------------------------------------
bod <- hist[!is.na(body) & nzchar(body) & !is.na(organisation) & nzchar(organisation)]
bod[, `:=`(org_key = norm_text(organisation), body_key = norm_text(body))]
update_mapping("bodies", c("org_key", "body_key"),
               unique(bod[, .(org_key, body_key, organisation, body)], by = c("org_key", "body_key")))
bod_ctx <- bod[, .(organisation = organisation[1], body = body[1], n_disclosures = .N,
                   n_current = sum(register_status == "current"), example = source_text[1]),
               by = .(org_key, body_key)]
bod_ctx <- merge(bod_ctx, orgs_map[, .(org_key, org_qid = fifelse(effective_status(orgs_map) == "matched", qid, ""))],
                 by = "org_key", all.x = TRUE)
bod_ctx[is.na(org_qid), org_qid := ""]
setcolorder(bod_ctx, c("org_key", "body_key", "organisation", "body", "org_qid", "n_disclosures", "n_current", "example"))
fwrite(bod_ctx[order(-n_disclosures)],
       file.path(WD$data_dir, "mapping_context_bodies.csv"))

# ---- roles ---------------------------------------------------------------------------------
rol <- hist[!is.na(role) & nzchar(role) & section != "§9"]
rol[, role_key := norm_text(role)]
rol <- rol[nzchar(role_key)]
role_names <- rol[, .N, by = .(role_key, role)][order(role_key, -N)][, .SD[1], by = role_key]
update_mapping("roles", "role_key", role_names[, .(role_key, role)])
fwrite(rol[, .(role = role[1], n_disclosures = .N, n_current = sum(register_status == "current"),
               sections = paste(sort(unique(section)), collapse = " "), example = source_text[1]),
           by = role_key][order(-n_disclosures)],
       file.path(WD$data_dir, "mapping_context_roles.csv"))

cat(sprintf("Mapping files in %s; context files in %s\n", WD$mapping_dir, WD$data_dir))
