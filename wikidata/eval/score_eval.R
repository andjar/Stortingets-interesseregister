# Score every cached run in wikidata/eval/results against the answer key.
#
# Usage (from the project root):
#   Rscript wikidata/eval/score_eval.R            # summary table for all runs
#   Rscript wikidata/eval/score_eval.R nemotron   # also list every error for runs matching "nemotron"
#
# Writes wikidata/eval/results/summary.csv.
#
# A predicted disclosure is matched to an answer-key disclosure in the same block
# when the organisation names are similar (or, if the key has no organisation,
# the roles are). Columns:
#   blocks     blocks answered (of 28)
#   found      answer-key disclosures matched / answer-key disclosures in those blocks
#   precision  matched predictions / all predictions (low = invented or split entries)
#   role, body, paid, shares, held_via   correct / checked, among matched disclosures
#   src_ok     predictions whose source_text really occurs in the input
#   num_bad    share counts whose digits do not occur in the input (invented/truncated numbers)
#   bad_json   blocks whose answer could not be parsed
#   s_block    mean seconds per block

suppressPackageStartupMessages(library(jsonlite))

args <- commandArgs(trailingOnly = TRUE)
verbose_pattern <- if (length(args) >= 1) args[[1]] else NA
eval_dir <- file.path("wikidata", "eval")

testset <- fromJSON(file.path(eval_dir, "testset.json"), simplifyVector = FALSE)
texts <- setNames(vapply(testset, `[[`, "", "text"), vapply(testset, `[[`, "", "id"))
gold <- fromJSON(file.path(eval_dir, "gold.json"), simplifyVector = FALSE)
gold_by_id <- split(gold, vapply(gold, `[[`, "", "id"))

nz <- function(x) if (is.null(x) || length(x) == 0 || (length(x) == 1 && is.na(x))) NULL else x

norm <- function(s) {
  s <- nz(s)
  if (is.null(s)) return("")
  s <- tolower(enc2utf8(as.character(s)))
  s <- gsub("[^\\p{L}\\p{N}\\s_]", " ", s, perl = TRUE)
  trimws(gsub("\\s+", " ", s, perl = TRUE))
}

sim <- function(a, b) {
  a <- norm(a); b <- norm(b)
  if (!nzchar(a) || !nzchar(b)) return(0)
  if (a == b) return(1)
  r <- 1 - as.numeric(adist(a, b)) / max(nchar(a), nchar(b))
  if (grepl(a, b, fixed = TRUE) && nchar(b) <= nchar(a) + 30) r <- max(r, 0.9)
  if (grepl(b, a, fixed = TRUE) && nchar(b) >= 0.6 * nchar(a)) r <- max(r, 0.9)
  r
}

# Role match; also accepts "role + body" so runs without a body field are scored fairly.
role_sim <- function(grole, p) {
  max(sim(grole, p$role), sim(grole, paste(nz(p$role) %||% "", nz(p$body) %||% "")))
}

parse_content <- function(content) {
  if (is.null(content) || !nzchar(content)) return(NULL)
  s <- sub("^.*?```(?:json)?\\s*", "", content, perl = TRUE)
  s <- sub("```.*$", "", s, perl = TRUE)
  if (!grepl("{", s, fixed = TRUE)) s <- content
  i <- regexpr("{", s, fixed = TRUE)
  j <- max(gregexpr("}", s, fixed = TRUE)[[1]])
  if (i < 0 || j < 0) return(NULL)
  out <- tryCatch(fromJSON(substr(s, i, j), simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(out) || is.null(out$disclosures)) return(NULL)
  out$disclosures
}

score_run <- function(run_dir, verbose = FALSE) {
  files <- list.files(run_dir, pattern = "\\.json$", full.names = TRUE)
  m <- list(blocks = 0, G = 0, P = 0, M = 0, role_ok = 0, role_n = 0, body_ok = 0, body_n = 0, paid_ok = 0, paid_n = 0,
            sh_ok = 0, sh_n = 0, via_ok = 0, via_n = 0, src_ok = 0, src_n = 0, num_bad = 0,
            bad_json = 0, secs = 0)
  errs <- character()
  note <- function(...) errs <<- c(errs, paste(...))

  for (f in files) {
    r <- fromJSON(f, simplifyVector = FALSE)
    id <- r$id
    golds <- gold_by_id[[id]]
    if (is.null(golds)) next
    m$blocks <- m$blocks + 1
    m$secs <- m$secs + (nz(r$seconds) %||% 0)
    preds <- parse_content(r$content)
    if (is.null(preds)) { m$bad_json <- m$bad_json + 1; preds <- list(); note(id, "BAD JSON") }
    m$G <- m$G + length(golds); m$P <- m$P + length(preds)

    txt <- norm(texts[[id]])
    txt_digits <- gsub("\\s", "", texts[[id]])
    for (p in preds) {
      m$src_n <- m$src_n + 1
      st <- norm(p$source_text)
      if (nzchar(st) && grepl(st, txt, fixed = TRUE)) m$src_ok <- m$src_ok + 1
      sc <- nz(p$share_count)
      if (!is.null(sc) && !grepl(format(as.numeric(sc), scientific = FALSE), txt_digits, fixed = TRUE)) {
        m$num_bad <- m$num_bad + 1
        note(id, "NUMBER NOT IN TEXT", nz(p$organisation) %||% "", sc)
      }
    }

    # Score every (answer key, prediction) pair, then pair them off best-first.
    pair_score <- function(g, p) {
      if (!is.null(nz(g$organisation))) {
        cands <- c(g$organisation, unlist(g$organisation_alt))
        o <- max(vapply(cands, function(cn) sim(cn, p$organisation), 0),
                 sim(paste(nz(g$body) %||% "", g$organisation), paste(nz(p$body) %||% "", nz(p$organisation) %||% "")))
        if (o < 0.8) return(0)
        o + (if (!is.null(nz(g$role))) 0.5 * role_sim(g$role, p) else 0) +
          (if (!is.null(nz(g$body))) 0.3 * sim(g$body, p$body) else 0)
      } else {
        s <- max(sim(g$role, p$role), sim(g$role, p$source_text))
        if (s < 0.6) 0 else s
      }
    }
    S <- matrix(0, length(golds), length(preds))
    for (gi in seq_along(golds)) for (pi in seq_along(preds)) S[gi, pi] <- pair_score(golds[[gi]], preds[[pi]])
    match_of <- rep(NA_integer_, length(golds))
    while (length(S) && max(S) > 0) {
      w <- which(S == max(S), arr.ind = TRUE)[1, ]
      match_of[w[1]] <- w[2]; S[w[1], ] <- 0; S[, w[2]] <- 0
    }
    used <- match_of[!is.na(match_of)]

    for (gi in seq_along(golds)) {
      g <- golds[[gi]]
      best <- match_of[gi]
      gname <- nz(g$organisation) %||% nz(g$role) %||% ""
      if (is.na(best)) { note(id, "MISSED", gname); next }
      m$M <- m$M + 1
      p <- preds[[best]]

      if (startsWith(id, "\u00a72") && !is.null(nz(g$role))) {
        m$role_n <- m$role_n + 1
        if (role_sim(g$role, p) >= 0.7) m$role_ok <- m$role_ok + 1
        else note(id, "ROLE", g$role, "->", nz(p$role) %||% "null")
      }
      if (!is.null(nz(g$body))) {
        m$body_n <- m$body_n + 1
        if (sim(g$body, p$body) >= 0.7) m$body_ok <- m$body_ok + 1
        else note(id, "BODY", gname, g$body, "->", nz(p$body) %||% "null")
      }
      if (!is.null(nz(g$paid))) {
        m$paid_n <- m$paid_n + 1
        if (identical(nz(p$paid), g$paid)) m$paid_ok <- m$paid_ok + 1
        else note(id, "PAID", gname, g$paid, "->", nz(p$paid) %||% "null")
      }
      if (isTRUE(g$is_holding)) {
        if (!is.null(nz(g$share_count))) {
          m$sh_n <- m$sh_n + 1
          if (!is.null(nz(p$share_count)) && as.numeric(p$share_count) == g$share_count) m$sh_ok <- m$sh_ok + 1
          else note(id, "SHARES", gname, g$share_count, "->", nz(p$share_count) %||% "null")
        }
        m$via_n <- m$via_n + 1
        ok <- if (!is.null(nz(g$held_via))) sim(g$held_via, p$held_via) >= 0.8 else is.null(nz(p$held_via))
        if (ok) m$via_ok <- m$via_ok + 1
        else note(id, "HELD_VIA", gname, nz(g$held_via) %||% "null", "->", nz(p$held_via) %||% "null")
      }
    }
    for (i in setdiff(seq_along(preds), used)) {
      note(id, "EXTRA", nz(preds[[i]]$role) %||% "", "/", nz(preds[[i]]$organisation) %||% "")
    }
  }

  if (verbose) { cat("\n#####", basename(run_dir), "\n"); cat(paste(" ", errs), sep = "\n") }
  frac <- function(a, b) sprintf("%d/%d", as.integer(a), as.integer(b))
  data.frame(
    run = basename(run_dir), blocks = m$blocks,
    found = frac(m$M, m$G), found_pct = if (m$G) round(100 * m$M / m$G) else NA,
    precision_pct = if (m$P) round(100 * m$M / m$P) else NA,
    role = frac(m$role_ok, m$role_n), body = frac(m$body_ok, m$body_n), paid = frac(m$paid_ok, m$paid_n),
    shares = frac(m$sh_ok, m$sh_n), held_via = frac(m$via_ok, m$via_n),
    src_ok = frac(m$src_ok, m$src_n), num_bad = m$num_bad, bad_json = m$bad_json,
    s_block = if (m$blocks) round(m$secs / m$blocks, 1) else NA,
    stringsAsFactors = FALSE
  )
}

`%||%` <- function(a, b) if (is.null(a)) b else a

run_dirs <- list.dirs(file.path(eval_dir, "results"), recursive = FALSE)
if (length(run_dirs) == 0) stop("No runs found in ", file.path(eval_dir, "results"))
summary <- do.call(rbind, lapply(run_dirs, function(d) {
  score_run(d, verbose = !is.na(verbose_pattern) && grepl(verbose_pattern, basename(d), fixed = TRUE))
}))
summary <- summary[order(-summary$found_pct, -summary$precision_pct), ]
cat("\n")
print(summary, row.names = FALSE, right = FALSE)
write.csv(summary, file.path(eval_dir, "results", "summary.csv"), row.names = FALSE, fileEncoding = "UTF-8")
