# Step 1: turn data/data.csv (one row per PDF text line) into blocks:
# one block = the text one representative registered under one section in one snapshot.
#
# Usage (from the project root):
#   Rscript wikidata/R/01_blocks.R
#
# Writes
#   wikidata/data/blocks.csv       one row per snapshot x person x section, with block_id
#   wikidata/data/block_texts.csv  one row per distinct block_id: the text and when it was seen
#
# block_id is a hash of person + section + text. The same text in many snapshots gets
# the same block_id, so it is only sent to the model once. Re-run this after every new
# snapshot; step 2 then only extracts the new block_ids.

source(file.path("wikidata", "R", "config.R"))

lines <- fread(WD$source_csv, encoding = "UTF-8", colClasses = "character")
lines[, row := .I]
lines <- lines[type != "None"]

# Section headings that appear at the start of a line, after the §-number.
headings <- c("Styreverv mv.", "Selvstendig næring", "Lønnet stilling m.v.",
              "Tidligere arbeidsgiver", "Framtidig arbeidsgiver", "Økonomisk støtte",
              "Eiendom i næring", "Aksjer m.v.", "Selskapsinteresser",
              "Opplysninger om selskapsgjeld", "Gjeld i næringsvirksomhet",
              "Utenlandsreiser", "Gaver", "Andre forhold")
heading_re <- paste0("^(", paste(gsub(".", "\\.", headings, fixed = TRUE), collapse = "|"), ")(\\s{2,}|$)")

# Fix: in some PDFs the §15 heading is printed as an indented "Andre forhold" without
# the §-number, so process_pdfs.R kept the previous section. Move those lines (and the
# lines after them, until the next § heading for the same person) to §15.
setorder(lines, date, row)
lines[, stripped := trimws(text)]
lines[, starts_15 := grepl("^Andre forhold(\\s{2,}|$)", stripped, perl = TRUE)]
lines[, new_section := startsWith(text, "§") | starts_15]
lines[, seg := cumsum(new_section), by = .(date, person)]
lines[, in_15 := starts_15[1], by = .(date, person, seg)]
n_moved <- lines[in_15 == TRUE & type != "§15", .N]
lines[in_15 == TRUE, type := "§15"]

# Clean each line: drop the "§N  Heading" prefix and layout indentation.
lines[, clean := sub("^§\\S+\\s*", "", stripped, perl = TRUE)]
lines[, clean := sub(heading_re, "", clean, perl = TRUE)]
lines[, clean := trimws(clean)]
lines <- lines[nzchar(clean)]

blocks <- lines[, .(text = paste(clean, collapse = "\n"), n_lines = .N, first_row = min(row)),
                by = .(date, person, section = type)]
blocks[, block_id := substr(vapply(paste(person, section, text, sep = "\u001f"),
                                   function(s) as.character(openssl::sha1(s)), ""), 1, 16)]

block_texts <- blocks[, .(first_seen = min(date), last_seen = max(date), n_snapshots = .N),
                      by = .(block_id, person, section, text)]
setorder(block_texts, -last_seen, person, section)

dir.create(WD$data_dir, recursive = TRUE, showWarnings = FALSE)
setorder(blocks, date, first_row)
fwrite(blocks[, .(date, person, section, block_id, n_lines)], WD$blocks_csv)
fwrite(block_texts, WD$block_texts_csv)

in_scope <- block_texts[section %in% WD$sections]
cat(sprintf(paste0(
  "Snapshots: %d (%s to %s)\n",
  "Blocks: %d, distinct texts: %d\n",
  "Distinct texts in extracted sections (%s): %d\n",
  "Lines moved to §15 (unmarked 'Andre forhold'): %d\n",
  "Wrote %s and %s\n"),
  uniqueN(blocks$date), min(blocks$date), max(blocks$date),
  nrow(blocks), nrow(block_texts),
  paste(WD$sections, collapse = " "), nrow(in_scope),
  n_moved, WD$blocks_csv, WD$block_texts_csv))
