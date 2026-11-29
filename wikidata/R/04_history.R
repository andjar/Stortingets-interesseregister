# Step 4: follow each disclosure across snapshots.
#
# Usage (from the project root):
#   Rscript wikidata/R/04_history.R
#
# Reads  wikidata/data/blocks.csv, wikidata/data/disclosures.csv (from step 3)
# Writes wikidata/data/history.csv, one row per disclosure_id:
#   disclosure_id   stable id: hash of person + section + organisation + body + role
#                   (for §9: person + section + organisation + held_via). Unchanged wording
#                   in the register = same id in every snapshot and every run.
#   first_seen, last_seen   first/last snapshot the disclosure appears in
#   periods         "from..to" runs; a gap means it was missing from some snapshots in between
#   next_snapshot   the person's first snapshot after last_seen (the disclosure ended between
#                   last_seen and this date); empty if it is still current or the person left
#   register_status current | removed (person still registered, disclosure gone) |
#                   person_left (person no longer in the register)
#   history_complete FALSE if some of this person's blocks in this section are not extracted
#                   yet, so first/last seen may change when the backlog is done
#   remaining columns: values from the latest snapshot the disclosure appears in
#
# If the wording of an organisation or role changes, the disclosure gets a new id (the old
# one shows as removed). Punctuation and letter case do not matter.

source(file.path("wikidata", "R", "config.R"))

blocks <- fread(WD$blocks_csv, encoding = "UTF-8", colClasses = "character")
disc <- fread(WD$disclosures_csv, encoding = "UTF-8", colClasses = "character")
if (nrow(disc) == 0) stop("No disclosures yet. Run steps 2 and 3 first.")

# ---- stable ids ---------------------------------------------------------------------------
is9 <- disc$section == "§9"
disc[, key := ifelse(is9,
  paste(person, section, norm_text(organisation), norm_text(held_via), sep = "|"),
  paste(person, section, norm_text(organisation), norm_text(body), norm_text(role), sep = "|"))]
# Disclosures with neither organisation nor role: fall back to the source text.
disc[norm_text(organisation) == "" & norm_text(role) == "",
     key := paste(person, section, norm_text(source_text), sep = "|")]
# The same key twice in one block (e.g. two identical lines): number them.
disc[, occ := seq_len(.N), by = .(block_id, key)]
disc[occ > 1, key := paste0(key, "#", occ)]
disc[, disclosure_id := substr(vapply(key, function(s) as.character(openssl::sha1(s)), ""), 1, 12)]

# ---- where does each disclosure appear ----------------------------------------------------
scope_blocks <- blocks[section %in% WD$sections]
extracted <- unique(disc$block_id)
occ <- merge(scope_blocks[, .(date, person, section, block_id)],
             disc[, .(block_id, disclosure_id, n = as.integer(n))],
             by = "block_id", allow.cartesian = TRUE)

latest_overall <- max(blocks$date)
person_dates <- unique(blocks[, .(person, date)])
setorder(person_dates, person, date)
person_last <- person_dates[, .(person_last = max(date)), by = person]

# Blocks in scope that have no extraction yet -> history may be incomplete for that person/section.
missing <- scope_blocks[!block_id %in% extracted, .(n_missing = .N), by = .(person, section)]

runs_of <- function(dates, all_dates) {
  # dates: snapshots where the disclosure appears; all_dates: the person's snapshots (sorted)
  idx <- match(sort(dates), all_dates)
  brk <- c(TRUE, diff(idx) != 1)
  starts <- all_dates[idx[brk]]
  ends <- all_dates[idx[c(brk[-1], TRUE)]]
  list(n = length(starts), text = paste(paste0(starts, "..", ends), collapse = ";"))
}

pd <- split(person_dates$date, person_dates$person)
hist <- occ[, {
  pdates <- pd[[person[1]]]
  r <- runs_of(date, pdates)
  ls <- max(date)
  li <- which(date == ls)[1]
  nxt <- pdates[pdates > ls]
  list(first_seen = min(date), last_seen = ls, n_snapshots = .N,
       n_periods = r$n, periods = r$text,
       next_snapshot = if (length(nxt)) nxt[1] else NA_character_,
       latest_block_id = block_id[li], latest_n = n[li])
}, by = .(disclosure_id, person, section)]

hist <- merge(hist, person_last, by = "person")
hist[, register_status := fifelse(last_seen == latest_overall, "current",
                          fifelse(person_last > last_seen, "removed", "person_left"))]
hist <- merge(hist, missing, by = c("person", "section"), all.x = TRUE)
hist[, history_complete := is.na(n_missing)]
hist[, n_missing := NULL]

# Values from the latest occurrence
vals <- disc[, .(block_id, latest_n = as.integer(n), role, body, organisation, org_number, paid,
                 share_count, share_percent, held_via, start, end, on_leave, source_text, flags)]
hist <- merge(hist, vals, by.x = c("latest_block_id", "latest_n"), by.y = c("block_id", "latest_n"),
              all.x = TRUE)

setcolorder(hist, c("disclosure_id", "person", "section", "role", "body", "organisation",
                    "held_via", "share_count", "share_percent", "paid", "org_number",
                    "start", "end", "on_leave", "first_seen", "last_seen", "next_snapshot",
                    "register_status", "n_snapshots", "n_periods", "periods", "history_complete",
                    "flags", "source_text", "latest_block_id", "latest_n", "person_last"))
setorder(hist, person, section, -last_seen, organisation)
fwrite(hist, WD$history_csv)

cat(sprintf("Disclosures followed: %d (from %d snapshots, latest %s)\n",
            nrow(hist), uniqueN(blocks$date), latest_overall))
print(hist[, .N, by = register_status][order(-N)], row.names = FALSE)
cat(sprintf("With gaps (more than one period): %d\n", hist[n_periods > 1, .N]))
cat(sprintf("Incomplete history (blocks not extracted yet): %d\n", hist[history_complete == FALSE, .N]))
cat(sprintf("Wrote %s\n", WD$history_csv))
