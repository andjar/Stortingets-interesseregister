# Step 3: read the cached model answers, apply your corrections, check them against the source
# text, and write
#   wikidata/data/disclosures.csv  one row per disclosure (with any flags)
#   wikidata/data/review.csv       only the problems, one row per flag, for manual review
#
# Usage (from the project root):
#   Rscript wikidata/R/03_validate.R
#
# Can be run at any time, also while the backlog is only partly extracted.
#
# ---- Corrections ---------------------------------------------------------------------------
# wikidata/corrections.csv is yours: the scripts create it (empty) but never change it.
# One row per correction; block_id and n are the columns of the same name in disclosures.csv
# or review.csv.
#   action = fix     change the disclosure (block_id, n): every non-empty field replaces the
#                    model's value; write NULL to empty a field
#   action = delete  drop the disclosure (block_id, n)
#   action = add     add a disclosure the model missed to block_id (leave n empty); fill the fields.
#                    It gets n = 9000 + its row number in corrections.csv, and is not text-checked
#   action = accept  the model was right: clear the flags of (block_id, n), or with n empty the
#                    block-level flags (LINE_NOT_USED, NO_DISCLOSURES, FAILED) of block_id
# Corrected disclosures are checked like the others (except accepted ones), and marked in the
# column `corrected`. A correction whose block or disclosure no longer exists (the text changed
# in a later snapshot, so it has a new block_id) is reported as STALE_CORRECTION.
#
# ---- Flags ---------------------------------------------------------------------------------
#   block level
#     FAILED              the model's answer could not be used (rerun 02 with --retry-failed,
#                         or add the disclosures by hand with action = add)
#     NO_DISCLOSURES      the model found nothing in a non-empty block (fine for pure comments)
#     LINE_NOT_USED       a source line is not covered by any disclosure (possible dropped entry)
#   disclosure level
#     SOURCE_NOT_IN_TEXT  source_text does not occur in the block text
#     ORG_NOT_IN_TEXT     organisation name does not occur in the block text
#     NUMBER_NOT_IN_TEXT  share_count / org_number digits do not occur in the block text
#     ORGNR_CHECKSUM      org_number fails the Norwegian mod-11 check
#     HELD_VIA_NOT_9      held_via set outside §9
#     HELD_VIA_NOT_IN_TEXT
#     PERCENT_RANGE       share_percent outside 0-100
#     EMPTY               neither role nor organisation
#     BAD_DATE            start/end not YYYY, YYYY-MM or YYYY-MM-DD

source(file.path("wikidata", "R", "config.R"))

prompt <- fromJSON(WD$prompt_file, simplifyVector = FALSE)
cache_dir <- file.path(WD$cache_dir, prompt$version)
blocks <- fread(WD$block_texts_csv, encoding = "UTF-8", colClasses = "character")
setkey(blocks, block_id)

files <- list.files(cache_dir, pattern = "\\.json$", full.names = TRUE)
if (length(files) == 0) stop("No cached extractions in ", cache_dir, ". Run 02_extract.R first.")

# ---- corrections ---------------------------------------------------------------------------
FIELDS <- c("role", "body", "organisation", "org_number", "paid", "share_count", "share_percent",
            "held_via", "start", "end", "on_leave", "source_text")
if (!file.exists(WD$corrections_csv)) {
  fwrite(as.data.table(setNames(replicate(length(FIELDS) + 4, character(), simplify = FALSE),
                                c("block_id", "n", "action", FIELDS, "note"))), WD$corrections_csv)
}
corr <- fread(WD$corrections_csv, encoding = "UTF-8", colClasses = "character", na.strings = NULL)
for (col in setdiff(c("block_id", "n", "action", FIELDS, "note"), names(corr))) corr[, (col) := ""]
corr[, `:=`(action = tolower(trimws(action)), n = trimws(n), row_id = .I)]
bad_action <- corr[!action %in% c("fix", "delete", "add", "accept")]
if (nrow(bad_action)) cat("Ignoring corrections with unknown action (rows", paste(bad_action$row_id, collapse = ", "), ")\n")
corr <- corr[action %in% c("fix", "delete", "add", "accept")]
corr_used <- integer()

typed <- function(field, value) {
  if (identical(value, "NULL")) return(NULL)
  if (field %in% c("share_count", "share_percent")) return(as.numeric(gsub(",", ".", gsub("\\s", "", value))))
  if (field == "on_leave") return(toupper(value) %in% c("TRUE", "T", "1", "JA", "YES"))
  value
}

# ---- helpers -------------------------------------------------------------------------------
val <- function(x) if (is.null(x) || length(x) == 0) NA else x
digits_only <- function(x) gsub("\\D", "", x)

orgnr_ok <- function(x) {
  d <- as.integer(strsplit(x, "")[[1]])
  if (length(d) != 9 || anyNA(d)) return(FALSE)
  r <- 11 - sum(d[1:8] * c(3, 2, 7, 6, 5, 4, 3, 2)) %% 11
  if (r == 11) r <- 0
  r != 10 && r == d[9]
}

skip_line <- function(nl) {
  nchar(nl) < 3 | grepl("^eierinteresser", nl) | grepl("^aksjer( m v| i)?$", nl)
}

disc_rows <- list()
review <- list()
add_review <- function(level, b, n, flag, detail) {
  review[[length(review) + 1]] <<- data.table(
    level = level, block_id = b$block_id, person = b$person, section = b$section,
    n = n, flag = flag, detail = as.character(detail), last_seen = b$last_seen)
}

# ---- per cached answer ---------------------------------------------------------------------
for (f in files) {
  r <- fromJSON(f, simplifyVector = FALSE)
  b <- blocks[J(r$block_id)]
  if (is.na(b$text)) next                # block no longer in data (e.g. data.csv rebuilt)
  text <- b$text
  ntext <- norm_text(text)
  text_digits <- digits_only(text)

  # The model's disclosures, numbered as in its answer
  ds <- if (isTRUE(r$ok)) (r$disclosures %||% list()) else list()
  nums <- seq_along(ds)
  corrected <- rep("", length(ds))
  accepted <- rep(FALSE, length(ds))
  block_accepted <- FALSE

  bc <- corr[block_id == b$block_id]
  for (i in seq_len(nrow(bc))) {
    cr <- bc[i]
    k <- match(suppressWarnings(as.integer(cr$n)), nums)
    if (cr$action == "add") {
      d <- list()
      for (fl in FIELDS) if (nzchar(cr[[fl]])) d[[fl]] <- typed(fl, cr[[fl]])
      ds[[length(ds) + 1]] <- d
      nums <- c(nums, 9000L + cr$row_id); corrected <- c(corrected, "added"); accepted <- c(accepted, FALSE)
    } else if (cr$action == "accept" && !nzchar(cr$n)) {
      block_accepted <- TRUE
    } else if (is.na(k)) {
      add_review("correction", b, cr$n, "STALE_CORRECTION",
                 sprintf("row %d of corrections.csv: no disclosure n=%s in this block", cr$row_id, cr$n))
      corr_used <- c(corr_used, cr$row_id)   # reported; not applied
      next
    } else if (cr$action == "delete") {
      corrected[k] <- "deleted"
    } else if (cr$action == "accept") {
      accepted[k] <- TRUE
    } else if (cr$action == "fix") {
      for (fl in FIELDS) if (nzchar(cr[[fl]])) ds[[k]][fl] <- list(typed(fl, cr[[fl]]))
      corrected[k] <- "fixed"
    }
    corr_used <- c(corr_used, cr$row_id)
  }
  keep <- corrected != "deleted"
  ds <- ds[keep]; nums <- nums[keep]; corrected <- corrected[keep]; accepted <- accepted[keep]

  if (!isTRUE(r$ok) && length(ds) == 0) {
    if (!block_accepted) add_review("block", b, NA, "FAILED", r$error %||% "")
    next
  }
  if (length(ds) == 0) {
    if (!block_accepted) add_review("block", b, NA, "NO_DISCLOSURES", substr(text, 1, 200))
    next
  }

  # Coverage: is every source line used by some disclosure?
  if (!block_accepted) {
    src_all <- norm_text(paste(vapply(ds, function(d) val(d$source_text) %||% "", ""), collapse = " "))
    src_tokens <- unique(strsplit(src_all, " ")[[1]])
    for (ln in strsplit(text, "\n", fixed = TRUE)[[1]]) {
      nl <- norm_text(ln)
      if (skip_line(nl) || grepl(nl, src_all, fixed = TRUE)) next
      tok <- strsplit(nl, " ")[[1]]; tok <- tok[nchar(tok) >= 3]
      if (length(tok) == 0 || mean(tok %in% src_tokens) >= 0.6) next
      add_review("block", b, NA, "LINE_NOT_USED", ln)
    }
  }

  for (j in seq_along(ds)) {
    d <- ds[[j]]; k <- nums[j]
    row <- data.table(
      block_id = b$block_id, person = b$person, section = b$section, n = k,
      role = val(d$role), body = val(d$body), organisation = val(d$organisation),
      org_number = val(d$org_number), paid = val(d$paid),
      share_count = val(d$share_count), share_percent = val(d$share_percent),
      held_via = val(d$held_via), start = val(d$start), end = val(d$end),
      on_leave = isTRUE(d$on_leave), source_text = val(d$source_text),
      first_seen = b$first_seen, last_seen = b$last_seen, n_snapshots = b$n_snapshots,
      model = r$model, prompt = r$prompt,
      corrected = if (accepted[j]) "accepted" else corrected[j], flags = "")
    flags <- character()
    chk <- function(cond, flag, detail) {
      # Accepted disclosures and the ones you added yourself are not checked.
      if (isTRUE(cond) && !accepted[j] && corrected[j] != "added") {
        flags <<- c(flags, flag); add_review("disclosure", b, k, flag, detail)
      }
    }

    st <- norm_text(row$source_text)
    chk(!nzchar(st) || !grepl(st, ntext, fixed = TRUE), "SOURCE_NOT_IN_TEXT", row$source_text %||% "")
    if (!is.na(row$organisation)) {
      chk(!grepl(norm_text(row$organisation), ntext, fixed = TRUE), "ORG_NOT_IN_TEXT", row$organisation)
    }
    if (!is.na(row$share_count)) {
      chk(!grepl(format(as.numeric(row$share_count), scientific = FALSE), text_digits, fixed = TRUE),
          "NUMBER_NOT_IN_TEXT", paste(row$organisation, row$share_count))
    }
    if (!is.na(row$org_number)) {
      on <- digits_only(row$org_number)
      chk(!grepl(on, text_digits, fixed = TRUE), "NUMBER_NOT_IN_TEXT", paste("org_number", row$org_number))
      chk(!orgnr_ok(on), "ORGNR_CHECKSUM", row$org_number)
    }
    if (!is.na(row$held_via)) {
      chk(b$section != "§9", "HELD_VIA_NOT_9", row$held_via)
      chk(!grepl(norm_text(row$held_via), ntext, fixed = TRUE), "HELD_VIA_NOT_IN_TEXT", row$held_via)
    }
    if (!is.na(row$share_percent)) {
      chk(row$share_percent < 0 || row$share_percent > 100, "PERCENT_RANGE", row$share_percent)
    }
    chk(is.na(row$role) && is.na(row$organisation), "EMPTY", row$source_text %||% "")
    for (dt in c(row$start, row$end)) {
      if (!is.na(dt)) chk(!grepl("^\\d{4}(-\\d{2}(-\\d{2})?)?$", dt), "BAD_DATE", dt)
    }
    row$flags <- paste(unique(flags), collapse = ";")
    disc_rows[[length(disc_rows) + 1]] <- row
  }
}

# Corrections for blocks that have no cached answer at all (or no longer exist)
for (cr_i in setdiff(corr$row_id, corr_used)) {
  cr <- corr[row_id == cr_i]
  if (cr$action == "accept" && !nzchar(cr$n) && file.exists(file.path(cache_dir, paste0(cr$block_id, ".json")))) next
  bb <- blocks[J(cr$block_id)]
  if (is.na(bb$text)) bb <- data.table(block_id = cr$block_id, person = NA, section = NA, last_seen = NA)
  add_review("correction", bb, cr$n, "STALE_CORRECTION",
             sprintf("row %d of corrections.csv: block not extracted or no longer in the data", cr_i))
}

disclosures <- rbindlist(disc_rows, fill = TRUE)
review_dt <- if (length(review)) rbindlist(review, fill = TRUE) else
  data.table(level = character(), block_id = character(), person = character(), section = character(),
             n = integer(), flag = character(), detail = character(), last_seen = character())
setorder(review_dt, -last_seen, person, section, n, na.last = TRUE)
fwrite(disclosures, WD$disclosures_csv)
fwrite(review_dt, WD$review_csv)

in_scope <- blocks[section %in% WD$sections, .N]
cat(sprintf("Cached answers: %d of %d blocks in scope (prompt %s)\n", length(files), in_scope, prompt$version))
cat(sprintf("Corrections: %d rows, %d stale (see review.csv)\n", nrow(corr), sum(sapply(review, function(x) x$flag) == "STALE_CORRECTION")))
cat(sprintf("Disclosures: %d, of which %d flagged\n", nrow(disclosures), sum(nzchar(disclosures$flags))))
if (nrow(review_dt)) {
  cat("Flags:\n")
  print(review_dt[, .N, by = flag][order(-N)], row.names = FALSE)
}
cat(sprintf("Wrote %s and %s\n", WD$disclosures_csv, WD$review_csv))
