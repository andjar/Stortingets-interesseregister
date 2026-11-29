# Step 8: write QuickStatements batches for what the comparison (step 7) found missing.
#
# Usage (from the project root):
#   Rscript wikidata/R/08_quickstatements.R                     # everything that is ready
#   Rscript wikidata/R/08_quickstatements.R --person Eskeland   # only persons matching a pattern
#   Rscript wikidata/R/08_quickstatements.R --kind create       # only one kind (create, end, reference)
#   Rscript wikidata/R/08_quickstatements.R --max 20            # at most 20 commands
#
# Reads wikidata/data/reconciliation.csv and history.csv, the mapping files, and the Wikidata
# snapshot. Writes to wikidata/output/quickstatements/<today>/:
#   batch_001.qs, ...  QuickStatements v1 commands (tab separated), at most WD$qs_batch_size each.
#                      Paste into https://quickstatements.toolforge.org/ (New batch > Version 1).
#   plan.csv           every command with the disclosure it comes from, in plain words: review this
#   skipped.csv        disclosures that were not ready, and why
#
# Kinds of commands
#   create     a new statement for status not_on_wikidata
#              §2 board/positions:  person  P39 (position held) = role item,
#                                   qualifier P2389 (organization directed by the office or position)
#                                   = body item if matched, else organisation
#              §4 §5 employment:    person  P108 (employer) = organisation
#              §9 shareholdings:    person  P1830 (owner of) = company, qualifiers P1107 (proportion)
#                                   and P1114 (quantity) when the register gives them
#              plus P580/P582 (start/end time) when the disclosure states them, and P1326 (latest
#              date) = the first snapshot without it, when it has ended
#   end        for status ended_still_open: add P1326 (latest date) to the existing statement
#   reference  for status on_wikidata_other_source: add the register as a reference to it
# Every command gets the reference: stated in (S248) = WD$register_qid (if set), reference URL
# (S854) = WD$qs_reference_url, and publication date (S577) = the latest snapshot that has the
# disclosure.
#
# Not ready (see skipped.csv): flagged extractions (fix or accept them in corrections.csv),
# unmatched roles, sections not in WD$qs_sections, persons who left before a next snapshot, and
# cases QuickStatements can't do safely: it finds statements by subject + property + value only,
# so a second "position held = board member" for the same person would be merged into the first
# (wrong organisation), and edits to one of several such statements could hit the wrong one.
# Only the first statement per person + property + value can go through QuickStatements; the
# rest are listed in skipped.csv, to add by hand in the Wikidata UI.
# After uploading, run steps 6 and 7 again so the statuses (and the next batch) are up to date.

source(file.path("wikidata", "R", "config.R"))

args <- commandArgs(trailingOnly = TRUE)
arg <- function(name, default = NULL) if (name %in% args) args[which(args == name) + 1] else default
person_pat <- arg("--person")
kinds      <- if (is.null(arg("--kind"))) c("create", "end", "reference") else strsplit(arg("--kind"), ",")[[1]]
max_cmd    <- as.integer(arg("--max", "1000000"))

if (!nzchar(WD$register_qid) && !nzchar(WD$qs_reference_url)) {
  stop("Set WD$register_qid or WD$qs_reference_url in config.R: every statement needs a reference.")
}

rec  <- fread(WD$recon_csv, encoding = "UTF-8", colClasses = "character")
hist <- fread(WD$history_csv, encoding = "UTF-8", colClasses = "character")
roles <- fread(file.path(WD$mapping_dir, "roles.csv"), encoding = "UTF-8", colClasses = "character", na.strings = NULL)
roles[, eff := effective_status(roles)]
wd_dir <- file.path(WD$data_dir, "wikidata")
st <- if (file.exists(file.path(wd_dir, "statements.csv")))
  fread(file.path(wd_dir, "statements.csv"), encoding = "UTF-8", colClasses = "character") else
  data.table(statement_id = character(), person_qid = character(), direction = character(), property = character(), item = character())

d <- merge(rec, hist[, .(disclosure_id, share_count, share_percent, start, end, flags, history_complete)],
           by = "disclosure_id", all.x = TRUE)
d[, role_key := norm_text(role)]
d <- merge(d, roles[eff == "matched", .(role_key, role_qid = qid)], by = "role_key", all.x = TRUE)
if (!is.null(person_pat)) d <- d[grepl(person_pat, person, ignore.case = TRUE)]

# ---- value formatting (QuickStatements v1) -------------------------------------------------
qs_time <- function(x) {
  x <- trimws(x)
  if (grepl("^\\d{4}-\\d{2}-\\d{2}$", x)) return(sprintf("+%sT00:00:00Z/11", x))
  if (grepl("^\\d{4}-\\d{2}$", x))        return(sprintf("+%s-00T00:00:00Z/10", x))
  if (grepl("^\\d{4}$", x))               return(sprintf("+%s-00-00T00:00:00Z/9", x))
  NA_character_
}
qs_num <- function(x) format(as.numeric(x), scientific = FALSE, trim = TRUE, drop0trailing = TRUE)
has <- function(x) !is.na(x) & nzchar(x)

reference <- function(snapshot) {
  ref <- character()
  if (nzchar(WD$register_qid)) ref <- c(ref, "S248", WD$register_qid)
  if (nzchar(WD$qs_reference_url)) ref <- c(ref, "S854", sprintf('"%s"', gsub("{date}", snapshot, WD$qs_reference_url, fixed = TRUE)))
  c(ref, "S577", qs_time(snapshot))
}

# QuickStatements v1 identifies a statement by subject + property + value only (not qualifiers).
# A new statement whose subject + property + value already exists is MERGED into the existing one,
# and an edit to an existing statement goes to an arbitrary one if there are several. Those cases
# are skipped (see skipped.csv) and must be done by hand in the Wikidata UI.
st[, subj := fifelse(direction == "out", person_qid, item)]
st[, obj  := fifelse(direction == "out", item, person_qid)]
existing <- st[has(subj) & has(obj), .N, by = .(key = paste(subj, property, obj))]
existing_n <- setNames(existing$N, existing$key)
batch_keys <- character()

plan <- list(); skipped <- list()
skip <- function(r, why) skipped[[length(skipped) + 1]] <<- data.table(
  disclosure_id = r$disclosure_id, person = r$person, section = r$section, role = r$role,
  organisation = r$organisation, status = r$status, reason = why)
add <- function(r, kind, fields, what) plan[[length(plan) + 1]] <<- data.table(
  disclosure_id = r$disclosure_id, person = r$person, section = r$section, kind = kind,
  what = what, command = paste(fields, collapse = "\t"))

end_qualifiers <- function(r) {
  q <- character()
  if (has(r$start) && !is.na(qs_time(r$start))) q <- c(q, "P580", qs_time(r$start))
  if (has(r$end) && !is.na(qs_time(r$end))) q <- c(q, "P582", qs_time(r$end))
  else if (r$register_status != "current" && has(r$next_snapshot)) q <- c(q, "P1326", qs_time(r$next_snapshot))
  q
}

for (i in seq_len(nrow(d))) {
  r <- d[i]
  if (!r$status %in% c("not_on_wikidata", "ended_still_open", "on_wikidata_other_source")) next
  if (has(r$flags)) { skip(r, paste("extraction flagged:", r$flags)); next }

  if (r$status == "not_on_wikidata" && "create" %in% kinds) {
    if (!r$section %in% WD$qs_sections) { skip(r, paste("section", r$section, "not in WD$qs_sections")); next }
    q_end <- end_qualifiers(r)
    if (r$section == "§2") {
      if (!has(r$role_qid)) { skip(r, paste0("role not matched in roles.csv: '", r$role, "'")); next }
      target <- if (has(r$body_qid)) r$body_qid else r$org_qid
      fields <- c(r$person_qid, "P39", r$role_qid, "P2389", target, q_end)
      what <- sprintf("%s: position held %s (%s), organisation %s", r$person, r$role, r$role_qid, target)
    } else if (r$section == "§9") {
      q <- character()
      if (has(r$share_percent)) q <- c(q, "P1107", qs_num(as.numeric(r$share_percent) / 100))
      if (has(r$share_count))   q <- c(q, "P1114", qs_num(r$share_count))
      fields <- c(r$person_qid, "P1830", r$org_qid, q, q_end)
      what <- sprintf("%s: owner of %s (%s)", r$person, r$organisation, r$org_qid)
    } else {
      fields <- c(r$person_qid, "P108", r$org_qid, q_end)
      what <- sprintf("%s: employer %s (%s)", r$person, r$organisation, r$org_qid)
    }
    key <- paste(fields[1:3], collapse = " ")
    if (key %in% names(existing_n) || key %in% batch_keys) {
      skip(r, paste("same person + property + value already exists (on Wikidata or earlier in this batch):",
                    "QuickStatements would merge into it; add by hand:", what))
      next
    }
    batch_keys <- c(batch_keys, key)
    add(r, "create", c(fields, reference(r$last_seen)), what)
  }

  if (r$status %in% c("ended_still_open", "on_wikidata_other_source")) {
    kind <- if (r$status == "ended_still_open") "end" else "reference"
    if (!kind %in% kinds) next
    if (kind == "end" && !has(r$next_snapshot)) { skip(r, "person left the register: no snapshot to bound the end"); next }
    ids <- strsplit(r$wd_statements, ";", fixed = TRUE)[[1]]
    for (sid in ids) {
      s <- st[statement_id == sid]
      if (nrow(s) != 1 || !has(s$item)) { skip(r, paste("statement not in the Wikidata snapshot:", sid)); next }
      # QuickStatements finds the existing statement by subject + property + value.
      subj <- s$subj; obj <- s$obj
      if ((existing_n[paste(subj, s$property, obj)] %||% 0) > 1) {
        skip(r, paste("several statements", subj, s$property, obj, "on Wikidata:",
                      "QuickStatements can't pick the right one; edit", sid, "by hand"))
        next
      }
      if (kind == "end") {
        fields <- c(subj, s$property, obj, "P1326", qs_time(r$next_snapshot), reference(r$last_seen))
        what <- sprintf("%s: %s %s ended in the register before %s (latest date)", r$person, s$property, r$organisation, r$next_snapshot)
      } else {
        fields <- c(subj, s$property, obj, reference(r$last_seen))
        what <- sprintf("%s: add the register as reference to %s %s", r$person, s$property, r$organisation)
      }
      add(r, kind, fields, what)
    }
  }
}

plan <- rbindlist(plan)
skipped <- if (length(skipped)) rbindlist(skipped) else data.table(reason = character())
out_dir <- file.path(WD$qs_dir, format(Sys.Date()))
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
unlink(list.files(out_dir, pattern = "^batch_\\d+\\.qs$", full.names = TRUE))

if (nrow(plan)) {
  plan <- unique(plan, by = "command")            # two disclosures can give the same command
  plan <- head(plan, max_cmd)
  plan[, batch := sprintf("batch_%03d.qs", (seq_len(.N) - 1) %/% WD$qs_batch_size + 1)]
  for (bf in unique(plan$batch)) {
    writeLines(plan[batch == bf, command], file.path(out_dir, bf), useBytes = TRUE)
  }
}
fwrite(plan, file.path(out_dir, "plan.csv"))
fwrite(skipped, file.path(out_dir, "skipped.csv"))

cat(sprintf("Commands: %d", nrow(plan)))
if (nrow(plan)) cat(sprintf(" (%s) in %d batch file(s)", paste(sprintf("%s %d", names(table(plan$kind)), table(plan$kind)), collapse = ", "),
                            uniqueN(plan$batch)))
cat(sprintf("\nSkipped: %d\n", nrow(skipped)))
if (nrow(skipped)) print(skipped[, .N, by = .(reason = sub(":.*", "", reason))][order(-N)], row.names = FALSE)
cat(sprintf("Wrote %s. Check plan.csv before uploading.\n", out_dir))
