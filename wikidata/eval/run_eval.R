# Run the extraction test set through one model and cache the raw answers.
#
# Usage (from the project root):
#   Rscript wikidata/eval/run_eval.R                                   # model and prompt from wikidata/R/config.R
#   Rscript wikidata/eval/run_eval.R google/gemma-4-31b-it:free        # another OpenRouter model
#   Rscript wikidata/eval/run_eval.R gemma3:4b ollama                  # local Ollama
#   Rscript wikidata/eval/run_eval.R <model> openrouter wikidata/eval/prompt_v2.json   # older prompt
#
# OpenRouter needs OPENROUTER_API_KEY in ~/.Renviron (never in the repo).
# Answers are cached in wikidata/eval/results/<provider>__<model>__<prompt version>/, one file
# per block. Re-running skips blocks already done, so after a rate limit just run it again.
# Score with: Rscript wikidata/eval/score_eval.R

source(file.path("wikidata", "R", "config.R"))
source(file.path("wikidata", "R", "llm.R"))

args <- commandArgs(trailingOnly = TRUE)
model    <- if (length(args) >= 1) args[[1]] else WD$model
provider <- if (length(args) >= 2) args[[2]] else if (length(args) >= 1 && !grepl("/", model)) "ollama" else WD$provider
eval_dir <- file.path("wikidata", "eval")
prompt_file <- if (length(args) >= 3) args[[3]] else WD$prompt_file

testset <- fromJSON(file.path(eval_dir, "testset.json"), simplifyVector = FALSE)
prompt  <- fromJSON(prompt_file, simplifyVector = FALSE)
# Older prompt files keep the schema separately and have no {person} / section_names.
if (is.null(prompt$schema)) prompt$schema <- fromJSON(file.path(eval_dir, "schema.json"), simplifyVector = FALSE)
if (is.null(prompt$section_names)) {
  prompt$section_names <- setNames(lapply(testset, `[[`, "section_name"), vapply(testset, `[[`, "", "section"))
}

slug <- function(x) gsub("[^A-Za-z0-9._-]+", "_", x)
out_dir <- file.path(eval_dir, "results", paste(provider, slug(model), prompt$version, sep = "__"))
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
llm_check_key(provider)
pause_s <- if (provider == "openrouter") WD$pause_s else 0

state <- new.env(); state$use_schema <- TRUE
cat(sprintf("Model %s via %s, prompt %s -> %s\n", model, provider, prompt$version, out_dir))
n_done <- 0
for (case in testset) {
  out_file <- file.path(out_dir, paste0(sub("§", "s", case$id, fixed = TRUE), ".json"))
  if (file.exists(out_file)) next
  msgs <- llm_messages(prompt, case$person, case$section, case$text)
  res <- llm_extract(msgs, prompt$schema, model, provider, state)
  if (isTRUE(res$rate_limited)) {
    cat("\nRate limit reached (HTTP 429). Done so far is cached; run the same command again later.\n")
    break
  }
  if (is.null(res$content)) {
    cat(sprintf("%-6s FAILED (HTTP %s): %s\n", case$id, res$status, res$error)); next
  }
  write_json(list(id = case$id, model = model, provider = provider, prompt = prompt$version,
                  response_format = res$format, seconds = round(res$seconds, 1),
                  served_by = res$served_by, content = res$content),
             out_file, auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null")
  n_done <- n_done + 1
  cat(sprintf("%-6s %5.1fs  %s\n", case$id, res$seconds, res$format))
  Sys.sleep(pause_s)
}
n_cached <- length(list.files(out_dir, pattern = "\\.json$"))
cat(sprintf("\n%d new answers, %d/%d blocks cached in %s\n", n_done, n_cached, length(testset), out_dir))
