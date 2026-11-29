# Calling the model. Shared by 02_extract.R and eval/run_eval.R.
# OpenAI-compatible chat API: OpenRouter, or a local Ollama.

suppressPackageStartupMessages({
  library(httr2)
  library(jsonlite)
})

llm_endpoint <- function(provider) {
  switch(provider,
    openrouter = "https://openrouter.ai/api/v1/chat/completions",
    ollama     = "http://localhost:11434/v1/chat/completions",
    stop("Unknown provider: ", provider))
}

llm_check_key <- function(provider) {
  if (provider == "openrouter" && !nzchar(Sys.getenv("OPENROUTER_API_KEY"))) {
    stop("OPENROUTER_API_KEY is not set. Add it to ~/.Renviron (Documents\\.Renviron on Windows) and restart R.")
  }
}

# Build the message list for one block.
llm_messages <- function(prompt, person, section, text) {
  section_name <- prompt$section_names[[section]] %||% ""
  user <- prompt$user_template
  for (f in c("person", "section", "section_name", "text")) {
    user <- gsub(paste0("{", f, "}"), get(f), user, fixed = TRUE)
  }
  c(list(list(role = "system", content = prompt$system)),
    prompt$shots,
    list(list(role = "user", content = user)))
}

# One HTTP request. Never throws on HTTP errors; returns status and body.
llm_request <- function(messages, schema, model, provider, use_schema = TRUE) {
  rf <- if (use_schema) {
    list(type = "json_schema", json_schema = list(name = "disclosures", strict = TRUE, schema = schema))
  } else {
    list(type = "json_object")
  }
  req <- request(llm_endpoint(provider)) |>
    req_body_json(list(model = model, messages = messages, temperature = 0, response_format = rf),
                  auto_unbox = TRUE, null = "null") |>
    req_timeout(900) |>
    req_error(is_error = function(resp) FALSE)
  if (provider == "openrouter") {
    req <- req_headers(req,
      Authorization  = paste("Bearer", Sys.getenv("OPENROUTER_API_KEY")),
      `HTTP-Referer` = "https://github.com/andjar/Stortingets-interesseregister",
      `X-Title`      = "Stortingets interesseregister")
  }
  resp <- tryCatch(req_perform(req), error = function(e) e)
  if (inherits(resp, "error")) return(list(status = 0L, body = conditionMessage(resp)))
  list(status = resp_status(resp), body = resp_body_string(resp))
}

# Pull the JSON object out of a model answer (tolerates ```json fences and extra text).
llm_parse_disclosures <- function(content) {
  if (is.null(content) || !nzchar(content)) return(NULL)
  i <- regexpr("{", content, fixed = TRUE)
  j <- max(gregexpr("}", content, fixed = TRUE)[[1]])
  if (i < 0 || j < i) return(NULL)
  out <- tryCatch(fromJSON(substr(content, i, j), simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(out) || !is.list(out) || is.null(out$disclosures)) return(NULL)
  out$disclosures
}

# Call the model for one block, with retries.
#   state: environment holding use_schema (switched off once a model rejects json_schema)
# Returns list(ok, status, content, disclosures, format, usage, served_by, seconds, error, rate_limited)
llm_extract <- function(messages, schema, model, provider, state, max_tries = 3) {
  t0 <- Sys.time()
  last <- NULL
  for (attempt in seq_len(max_tries)) {
    res <- llm_request(messages, schema, model, provider, use_schema = state$use_schema)
    if (res$status == 400 && state$use_schema) {
      # Model/provider doesn't support json_schema: use JSON mode from now on.
      state$use_schema <- FALSE
      res <- llm_request(messages, schema, model, provider, use_schema = FALSE)
    }
    last <- res
    if (res$status == 429) {
      if (attempt < max_tries) { Sys.sleep(60); next }
      return(list(ok = FALSE, rate_limited = TRUE, status = 429L, error = substr(res$body, 1, 300),
                  seconds = as.numeric(difftime(Sys.time(), t0, units = "secs"))))
    }
    if (res$status == 0 || res$status >= 500) { Sys.sleep(10 * attempt); next }
    if (res$status >= 400) break

    parsed <- tryCatch(fromJSON(res$body, simplifyVector = FALSE), error = function(e) NULL)
    content <- tryCatch(parsed$choices[[1]]$message$content, error = function(e) NULL) %||% ""
    if (!is.null(parsed$error)) { last$body <- toJSON(parsed$error, auto_unbox = TRUE); Sys.sleep(5); next }
    disclosures <- llm_parse_disclosures(content)
    if (is.null(disclosures) && attempt < max_tries) { Sys.sleep(2); next }
    return(list(ok = !is.null(disclosures), rate_limited = FALSE, status = res$status,
                content = content, disclosures = disclosures,
                format = if (state$use_schema) "json_schema" else "json_object",
                usage = parsed$usage, served_by = parsed$provider %||% NA,
                error = if (is.null(disclosures)) "answer was not valid JSON with 'disclosures'" else NA,
                seconds = as.numeric(difftime(Sys.time(), t0, units = "secs"))))
  }
  list(ok = FALSE, rate_limited = FALSE, status = last$status, error = substr(last$body, 1, 300),
       seconds = as.numeric(difftime(Sys.time(), t0, units = "secs")))
}
