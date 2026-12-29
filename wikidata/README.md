# Wikidata pipeline

Turns the register into structured disclosures, matches them to Wikidata, and compares the two
in both directions: what the register says that Wikidata lacks, and what Wikidata says about
the representatives. Run every command from the project root. Settings are in `R/config.R`.

## Steps

| Step | Script | Output |
|---|---|---|
| 1. Blocks | `R/01_blocks.R` | `data/blocks.csv`, `data/block_texts.csv` |
| 2. Extract | `R/02_extract.R` | `cache/extractions/<prompt>/<block_id>.json` (one model answer per block) |
| 3. Check | `R/03_validate.R` | `data/disclosures.csv`, `data/review.csv` |
| 4. History | `R/04_history.R` | `data/history.csv` (one row per disclosure across all snapshots) |
| 5. Mapping | `R/05_mapping.R` | adds new names to `mapping/*.csv` and writes `data/mapping_context_*.csv` |
| 5b. Reconcile | `R/05b_reconcile.R` | suggests / applies Q-ids via Brønnøysundregistrene (`data.brreg.no`) and Wikidata `P2333`/search |
| 6. Wikidata | `R/06_fetch_wikidata.R` | `data/wikidata/` (what Wikidata says about the matched persons) |
| 7. Compare | `R/07_compare.R` | `data/reconciliation.csv`, `data/wikidata_only.csv`, `data/reconciliation_persons.csv` |
| 8. QuickStatements | `R/08_quickstatements.R` | `output/quickstatements/<date>/batch_*.qs`, `plan.csv`, `skipped.csv` |
| Website | `generate_book.R` + `R/book_pages.R` | a Wikidata section on every politician page and a reconciliation overview page |

Run as `Rscript wikidata/R/01_blocks.R` and so on.

**1. Blocks.** One block is the text one representative registered under one section in one
snapshot. Its id is a hash of person + section + text, so text that is unchanged across many
snapshots is extracted once. Text under an unmarked "Andre forhold" heading (a parsing error in
some PDFs) is moved to §15.

**2. Extract.** Sends blocks without a cached answer to the model, newest snapshot first. Each
answer is saved as soon as it arrives; stop with Ctrl+C and rerun any time. Commit the cache.

**3. Check.** Every source line must be used; source text, organisations, holding companies and
numbers must occur in the block text; org numbers must pass mod-11; `held_via` only in §9.
Flags are listed at the top of the script; `review.csv` holds only the problems.

Fix what you find in `wikidata/corrections.csv` (created empty on the first run, never changed
by the scripts). `block_id` and `n` come from `review.csv` / `disclosures.csv`:

| action | n | Effect |
|---|---|---|
| `fix` | the disclosure | non-empty fields replace the model's values; `NULL` empties a field |
| `delete` | the disclosure | drops it |
| `add` | empty | adds a disclosure the model missed (gets n = 9000 + row number; not text-checked) |
| `accept` | the disclosure, or empty | the model was right: clears that disclosure's flags, or the block's flags |

Corrections survive reruns. When a later snapshot changes the text, the block gets a new id and
the correction shows up in `review.csv` as `STALE_CORRECTION`.

**4. History.** Gives each disclosure a stable `disclosure_id` (person + section + organisation +
body + role; for §9 organisation + holding company) and follows it across snapshots:
`first_seen`, `last_seen`, gaps, `next_snapshot` (it ended between `last_seen` and this date) and
`register_status`: current, removed, or person_left.

**5. Mapping.** Your decisions live in `wikidata/mapping/` and are committed:

| File | Key | Matched to |
|---|---|---|
| `persons.csv` | person string as in the PDFs | the person's Q-id (several strings may share one Q-id) |
| `orgs.csv` | normalised organisation name | organisation Q-id (also holding companies) |
| `bodies.csv` | organisation + body | Q-id of the body, e.g. Moss kommunestyre |
| `roles.csv` | normalised role | Q-id of the position, e.g. board member |

Fill in `qid` (and optionally `status`: `unreviewed`, `matched`, `no_item`, `skip`,
`needs_review`). A valid Q-id counts as matched; `skip` excludes a row whatever its Q-id. The
script only adds rows for new names and never changes yours, so run it after every snapshot.
`data/mapping_context_*.csv` shows how often each name occurs, any extracted `org_number`, and an
example line, to help.

**5b. Reconcile.** Automates matching for unreviewed / `needs_review` rows in `persons.csv`,
`orgs.csv`, `bodies.csv` and `roles.csv`, ordered by disclosure count (highest impact first):

- **Persons**: fetches representatives and government members from Stortinget's open API
  (`data.stortinget.no`) and matches `perid` → Wikidata `P3072` (Stortinget biography ID), while
  caching dates of birth for Brreg `/roller` disambiguation.
- **Organisations**: propagates Q-ids across legal-form variants (`Equinor` / `Equinor ASA`),
  matches extracted 9-digit `org_number`s against Wikidata `P2333`, looks up remaining Norwegian
  names in Brønnøysundregistrene (`data.brreg.no`, skipping foreign legal forms, falling back to
  `/underenheter`, and disambiguating ties via `/enheter/{orgnr}/roller` using the representative's
  DOB + surname) → `P2333`, and falls back to Wikidata `wbsearchentities` (`en` first for foreign
  organisations) scored via `wbgetentities` (`is_org`, `P17 = Norway`, `P2333`).
- **Bodies**: searches normalised Norwegian council/body names (`Alta kommunestyre`, etc.),
  verifying parent links (`P361`/`P749`/`P1001`/`P131`) against `org_qid`.
- **Roles**: matches against `P39` labels already in the local Wikidata snapshot, then Wikidata
  search on the Norwegian `role_key` (which also repairs rows stuck in `needs_review`).

Run without `--apply` first to inspect `wikidata/data/reconcile_suggestions_*.csv`, then rerun with
`--apply` to write high-confidence matches into `mapping/*.csv` (existing `matched`, `no_item` and
`skip` rows are never overwritten). Options: `--only persons,orgs,bodies,roles`, `--max 200`,
`--min-disclosures 2`, `--offline`, `--refresh`, `--apply-no-item`. API responses are cached in
`wikidata/cache/reconcile/` so runs can be interrupted and resumed.

**6. Wikidata.** For every matched person: statements on the person (position held, employer,
member of, owner of) and on other items pointing to the person (board member, owned by,
chairperson, director/manager, CEO, corporate officer), with qualifiers and references. One
snapshot, overwritten each run; commit it to keep the history. The property lists are in
`config.R`.

**7. Compare.** A disclosure counts as on Wikidata when one of the person's statements points
to the organisation's (or body's) Q-id, directly or through a linking qualifier such as "of"
(P642), *and* the property fits the section (e.g. §9 only owner of / owned by). Statuses, with
Norwegian and English labels for the web page in the file:

| Status | Meaning |
|---|---|
| `on_wikidata_register_ref` | On Wikidata, citing the register |
| `on_wikidata_other_source` | On Wikidata from another source: add a reference rather than a new statement |
| `ended_still_open` | Gone from the register, but the Wikidata statement has no end time |
| `not_on_wikidata` | Person and organisation matched, statement missing: ready to import |
| `org_not_matched` / `org_no_item` | Organisation not matched yet / checked, no item |
| `person_not_matched` | Person not matched yet |
| `no_organisation` | The disclosure names no organisation |
| `indirect_holding` | Shares held through a company (§9); not compared directly |
| `skipped` | Set to skip in the mapping files |

**8. QuickStatements.** Writes batches for [QuickStatements](https://quickstatements.toolforge.org/)
(New batch, Version 1), uploaded with your own account. Check `plan.csv` (every command in plain
words) before uploading, then run steps 6 and 7 again so the statuses are up to date.

- `not_on_wikidata` → new statement. §2: position held (P39) = role item, with *organization
  directed by the office or position* (P2389) = body or organisation (P642 "of" is deprecated
  for this). §4/§5: employer (P108). §9: owner of (P1830), with proportion (P1107) and quantity
  (P1114) when given. Start/end time when the disclosure states them; latest date (P1326) = the
  first snapshot without it, when it has ended.
- `ended_still_open` → latest date (P1326) added to the existing statement.
- `on_wikidata_other_source` → the register added as a reference.
- Every command is referenced: stated in (S248) = `register_qid`, reference URL (S854) =
  `qs_reference_url` (Stortinget's register page by default), and publication date (S577) = the
  latest snapshot with the disclosure.

Skipped, with the reason in `skipped.csv`: flagged extractions, unmatched roles, sections not in
`qs_sections` (§3 and §6 by default), and what QuickStatements can't do safely. It finds
statements by subject + property + value only, so a second *position held = board member* for
the same person would be merged into the first one (with the wrong organisation). Only the first
such statement per person and role item goes in a batch; add the others by hand in Wikidata.
Options: `--person <pattern>` (try one person first), `--kind create,end,reference`, `--max 20`.

`wikidata_only.csv` lists statements about matched persons that match no disclosure ("On
Wikidata, not in the register"). Positions without a linking qualifier, such as member of the
Storting, are left out. The register covers only some kinds of interest and only snapshots since
2023, so this list is not a list of undeclared interests, and the page should say so.
`reconciliation_persons.csv` has counts per person and status, also for people with nothing to
register, for an overview page.

"Citing the register" means stated in (P248) = `register_qid` in `config.R` (fill in once that
item exists, or set `WD_REGISTER_QID`), or a reference URL matching `register_url_patterns`.

**Website.** `generate_book.R` sources `R/book_pages.R` when `wikidata/data/reconciliation.csv`
exists. It then adds a "Wikidata" section to each politician page (every registered interest
with its status and links to the Wikidata statements, plus "On Wikidata, not in the register"
with a caveat) and an overview page `indexes/wikidata.qmd` (totals and one row per representative),
linked from the navigation bar. Without the file the website is built as before. Commit
`wikidata/data/` so the GitHub Actions build sees it; the website needs no extra R packages.

## Setup

1. R packages: `data.table`, `jsonlite`, `httr2` (brings `openssl`).
2. `OPENROUTER_API_KEY=sk-or-...` in `~/.Renviron` (on Windows usually `Documents\.Renviron`); restart R.

## Running the backlog

```sh
Rscript wikidata/R/01_blocks.R
Rscript wikidata/eval/run_eval.R          # check the prompt on the 28 test blocks first
Rscript wikidata/eval/score_eval.R
Rscript wikidata/R/02_extract.R --dry-run # how many blocks are left
Rscript wikidata/R/02_extract.R           # repeat until nothing is left
Rscript wikidata/R/03_validate.R
```

About 1,700 blocks at roughly 30 seconds each. OpenRouter's free models allow 50 requests per
day, or 1,000 per day after a one-time purchase of $10 in credits; when the limit is hit the
script stops, so run it again the next day. Options for `02_extract.R`: `--dry-run`, `--max 40`,
`--retry-failed`. Another model for one run: `WD_MODEL=... Rscript ...` (PowerShell:
`$env:WD_MODEL="..."` first); a local model: `WD_PROVIDER=ollama`.

Steps 4–7 can be run at any time, also with a partly extracted backlog (`history_complete`
in `history.csv` says where the history may still change).

## After each new snapshot

Run `process_pdfs.R` as before, then steps 1–7 (and 8 if you want to upload), then `generate_book.R`. Only new or changed texts go to the model, and
only new names are added to the mapping files.

## Order of work

1. Backlog: steps 1–3; fix or accept flagged extractions in `corrections.csv`; rerun step 3.
2. Steps 4–5; match persons, organisations, bodies and roles in `mapping/` (in R or by hand).
3. Steps 6–7; rebuild the website to see the reconciliation.
4. Step 8 for a single person first (`--person ...`), upload, steps 6–7 again, then the rest.

## Test kit

`eval/` holds 28 hand-checked blocks for comparing models and prompts. See `eval/README.md`.
