# Shared settings for the Wikidata pipeline. Sourced by the numbered scripts.
# Run all scripts from the project root (the folder with Stortingets-interesseregister.Rproj).

suppressPackageStartupMessages({
  library(data.table)
  library(jsonlite)
})

WD <- list(
  # Input: the line-level file written by process_pdfs.R
  source_csv   = file.path("data", "data.csv"),

  # Outputs
  data_dir     = file.path("wikidata", "data"),
  cache_dir    = file.path("wikidata", "cache", "extractions"),
  prompt_file  = file.path("wikidata", "prompt", "prompt_v3.json"),

  # Register sections sent to the model. Others (§7 support, §8 real estate, §9a debt,
  # §10 trips, §11 gifts, §15 other) are kept in blocks.csv but not extracted.
  sections     = c("§2", "§3", "§4", "§5", "§6", "§9"),

  # Model (OpenRouter). Override for one run with: WD_MODEL=... Rscript ...
  model        = Sys.getenv("WD_MODEL", "nvidia/nemotron-3-ultra-550b-a55b:free"),
  provider     = Sys.getenv("WD_PROVIDER", "openrouter"),

  # Wikidata. register_qid: the item for "Stortingets register over verv og økonomiske
  # interesser", used in references ("stated in", P248). Fill in once the item exists.
  register_qid = Sys.getenv("WD_REGISTER_QID", ""),
  # Reference URLs that count as citing the register (in addition to stated in = register_qid).
  # Narrowed to register paths so Stortinget biography/news pages do not falsely count as register citations.
  register_url_patterns = c("verv-og-okonomiske-interesser", "okonomiske-interesser", "Stortingets-interesseregister"),
  # Qualifiers that tie a statement to an organisation, e.g. position held "board member" +
  # organization directed by the office or position (P2389) X. P642 ("of") is deprecated for
  # this but still common on existing statements, so it is recognised when comparing.
  wd_link_qualifiers = c("P2389", "P642", "P108"),
  # Qualifiers indicating a statement has ended (P582 end time, P1326 latest date written by step 8).
  wd_end_qualifiers  = c("P582", "P1326"),
  # Which Wikidata properties can express a disclosure from each section
  section_props = list(
    "\u00a72" = c("P39", "P463", "P3320", "P488", "P1037", "P2828", "P169"),
    "\u00a73" = c("P108", "P1830", "P127"),
    "\u00a74" = c("P108", "P39", "P1037", "P169", "P2828"),
    "\u00a75" = c("P108", "P39"),
    "\u00a76" = c("P108", "P39"),
    "\u00a79" = c("P1830", "P127")),
  # Properties on the person / on other items pointing to the person that can match a disclosure
  wd_props_out = c("P39", "P108", "P463", "P1830"),
  wd_props_in  = c("P3320", "P127", "P488", "P1037", "P169", "P2828"),
  # QuickStatements (step 8). Reference URL for every statement; {date} is replaced by the
  # snapshot date if present. The PDFs are not in the repository (*.pdf is git-ignored), so the
  # default is Stortinget's register page; the edition is given by the publication date (S577).
  qs_reference_url = "https://www.stortinget.no/no/stortinget-og-demokratiet/representantene/okonomiske-interesser/",
  qs_sections   = c("\u00a72", "\u00a74", "\u00a75", "\u00a79"),
  qs_batch_size = 100,
  wdqs_endpoint = Sys.getenv("WD_WDQS", "https://query.wikidata.org/sparql"),
  wd_api        = Sys.getenv("WD_API", "https://www.wikidata.org/w/api.php"),
  brreg_api     = Sys.getenv("WD_BRREG_API", "https://data.brreg.no/enhetsregisteret/api"),
  stortinget_api = Sys.getenv("WD_STORTINGET_API", "https://data.stortinget.no/eksport"),
  stortinget_periods = c("2021-2025", "2025-2029"),
  reconcile_cache_dir = file.path("wikidata", "cache", "reconcile"),
  user_agent   = "Stortingets-interesseregister/0.1 (https://github.com/andjar/Stortingets-interesseregister)",

  # OpenRouter free models: 20 requests/minute
  pause_s      = as.numeric(Sys.getenv("WD_PAUSE", "3.5"))
)

WD$blocks_csv      <- file.path(WD$data_dir, "blocks.csv")
WD$block_texts_csv <- file.path(WD$data_dir, "block_texts.csv")
WD$disclosures_csv <- file.path(WD$data_dir, "disclosures.csv")
WD$review_csv      <- file.path(WD$data_dir, "review.csv")
WD$errors_csv      <- file.path(WD$data_dir, "extract_errors.csv")
WD$history_csv     <- file.path(WD$data_dir, "history.csv")
WD$corrections_csv <- file.path("wikidata", "corrections.csv")
WD$qs_dir          <- file.path("wikidata", "output", "quickstatements")
WD$mapping_dir     <- file.path("wikidata", "mapping")
WD$recon_csv       <- file.path(WD$data_dir, "reconciliation.csv")
WD$wd_only_csv     <- file.path(WD$data_dir, "wikidata_only.csv")
WD$recon_persons_csv <- file.path(WD$data_dir, "reconciliation_persons.csv")

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# Lower-case, strip punctuation, collapse whitespace. Used for text comparisons in checks.
norm_text <- function(x) {
  x <- tolower(enc2utf8(as.character(x)))
  x[is.na(x)] <- ""
  x <- gsub("[^\\p{L}\\p{N}\\s]", " ", x, perl = TRUE)
  trimws(gsub("\\s+", " ", x, perl = TRUE))
}

# Core organisation name: norm_text() with common Nordic/international legal-form affixes stripped.
# Used to group spelling variants (e.g. "Equinor" and "Equinor ASA") during reconciliation.
norm_org_core <- function(x) {
  s <- norm_text(x)
  s <- gsub("^(stiftelsen|stiftinga|foreningen|foreininga|sameiet|borettslaget)\\s+", "", s, perl = TRUE)
  s <- gsub("\\s+(a\\s+s|as|asa|ans|da|ba|sa|ks|nuf|enk|iks|kf|fkf|ab|aps|plc|ltd|limited|inc|gmbh|ag|nv|se|llc|corp|oy|oyj|kg|bv|holding)(\\s+(as|asa|ab|ltd|inc))?$", "", s, perl = TRUE)
  trimws(gsub("\\s+", " ", s, perl = TRUE))
}

# Detect clearly foreign legal-form suffixes so Brønnøysundregistrene can be skipped.
is_foreign_org <- function(x) {
  s <- norm_text(x)
  grepl("\\b(plc|ltd|limited|inc|corp|llc|gmbh|ag|nv|se|ab|aps|oy|oyj|kg|bv|bhd|pty|srl|spa|sarl)$", s, perl = TRUE)
}

# Mapping status as used downstream: a valid Q-id means matched, unless the row says skip.
effective_status <- function(m) {
  st <- ifelse(is.na(m$status) | !nzchar(m$status), "unreviewed", m$status)
  has_q <- !is.na(m$qid) & grepl("^Q[0-9]+$", m$qid)
  ifelse(st == "skip", "skip", ifelse(has_q, "matched", ifelse(st == "matched", "needs_review", st)))
}
