# Step 2: send every block that has not been extracted yet to the model, and cache the answer.
#
# Usage (from the project root):
#   Rscript wikidata/R/02_extract.R                 # extract everything not yet cached
#   Rscript wikidata/R/02_extract.R --dry-run       # only count what is left
#   Rscript wikidata/R/02_extract.R --max 40        # stop after 40 requests
#   Rscript wikidata/R/02_extract.R --retry-failed  # also redo blocks whose answer was unusable
#
# Needs OPENROUTER_API_KEY in ~/.Renviron. Model and prompt are set in wikidata/R/config.R.
#
# Each answer is saved as wikidata/cache/extractions/<prompt version>/<block_id>.json as soon
# as it arrives, so the script can be stopped at any time (Ctrl+C) and simply run again.
# Blocks from the newest snapshot go first. If the daily limit is reached (OpenRouter free
# models: 50 requests/day, or 1,000/day after a one-time $10 credit purchase), the script
# stops; run it again the next day.

source(file.path("wikidata", "R", "config.R"))
source(file.path("wikidata", "R", "llm.R"))

args <- commandArgs(trailingOnly = TRUE)
dry_run      <- "--dry-run" %in% args
retry_failed <- "--retry-failed" %in% args
max_req      <- if ("--max" %in% args) as.integer(args[which(args == "--max") + 1]) else Inf

if (!file.exists(WD$block_texts_csv)) stop("Run wikidata/R/01_blocks.R first.")
prompt <- fromJSON(WD$prompt_file, simplifyVector = FALSE)
out_dir <- file.path(WD$cache_dir, prompt$version)
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

todo <- fread(WD$block_texts_csv, encoding = "UTF-8", colClasses = "character")[section %in% WD$sections]
todo[, cache_file := file.path(out_dir, paste0(block_id, ".json"))]
todo[, cached := file.exists(cache_file)]
if (retry_failed && any(todo$cached)) {
  idx <- which(todo$cached)
  failed <- vapply(todo$cache_file[idx], function(f) !isTRUE(fromJSON(f)$ok), TRUE)
  set(todo, idx[failed], "cached", FALSE)
}
left <- todo[cached == FALSE]
setorder(left, -last_seen, person, section)

cat(sprintf("Prompt %s, model %s (%s)\n%d blocks in scope, %d cached, %d left\n",
            prompt$version, WD$model, WD$provider, nrow(todo), sum(todo$cached), nrow(left)))
if (dry_run || nrow(left) == 0) quit(save = "no")
llm_check_key(WD$provider)

state <- new.env()
state$use_schema <- TRUE
n_req <- 0; n_ok <- 0; n_fail <- 0; consecutive_fail <- 0
t_start <- Sys.time()

for (i in seq_len(nrow(left))) {
  if (n_req >= max_req) { cat(sprintf("\nStopped after --max %d requests.\n", max_req)); break }
  b <- left[i]
  msgs <- llm_messages(prompt, b$person, b$section, b$text)
  res <- llm_extract(msgs, prompt$schema, WD$model, WD$provider, state)
  n_req <- n_req + 1

  if (isTRUE(res$rate_limited)) {
    cat("\nRate limit reached (HTTP 429) and still there after waiting.",
        "Probably the daily limit: run the same command again tomorrow.\n")
    break
  }

  if (!is.null(res$content)) {
    # Got an answer (usable or not): cache it so it is not paid for twice.
    write_json(list(block_id = b$block_id, person = b$person, section = b$section,
                    ok = res$ok, model = WD$model, provider = WD$provider,
                    prompt = prompt$version, response_format = res$format,
                    served_by = res$served_by, seconds = round(res$seconds, 1),
                    usage = res$usage, extracted_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
                    error = res$error, disclosures = res$disclosures, content = res$content),
               b$cache_file, auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null")
  }
  if (isTRUE(res$ok)) {
    n_ok <- n_ok + 1; consecutive_fail <- 0
    cat(sprintf("[%d/%d] %s %-4s %-40s %3d disclosures %5.1fs\n", i, nrow(left), b$block_id, b$section,
                substr(b$person, 1, 40), length(res$disclosures), res$seconds))
  } else {
    n_fail <- n_fail + 1; consecutive_fail <- consecutive_fail + 1
    cat(sprintf("[%d/%d] %s %-4s %-40s FAILED (HTTP %s): %s\n", i, nrow(left), b$block_id, b$section,
                substr(b$person, 1, 40), res$status, res$error))
    fwrite(data.table(time = format(Sys.time()), block_id = b$block_id, status = res$status,
                      error = res$error), WD$errors_csv, append = file.exists(WD$errors_csv))
    if (consecutive_fail >= 5) { cat("\n5 failures in a row: stopping. See", WD$errors_csv, "\n"); break }
  }
  Sys.sleep(WD$pause_s)
}

mins <- as.numeric(difftime(Sys.time(), t_start, units = "mins"))
remaining <- nrow(left) - n_ok
cat(sprintf("\nThis run: %d requests, %d ok, %d failed, %.0f min. Left: %d blocks.\n",
            n_req, n_ok, n_fail, mins, remaining))
if (remaining > 0) cat("Run the same command again to continue.\n")
cat("Then run: Rscript wikidata/R/03_validate.R\n")
