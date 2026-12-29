# Step 5b: automated reconciliation for persons, orgs, bodies, and roles.
#
# Usage (from the project root):
#   Rscript wikidata/R/05b_reconcile.R                        # dry-run: write suggestions CSVs only
#   Rscript wikidata/R/05b_reconcile.R --apply                # also write high-confidence matches to mapping/*.csv
#   Rscript wikidata/R/05b_reconcile.R --only orgs --max 200  # reconcile top 200 unmatched orgs
#   Rscript wikidata/R/05b_reconcile.R --min-disclosures 2    # focus on entries appearing >= 2 times
#   Rscript wikidata/R/05b_reconcile.R --offline              # local matching + cache only (no HTTP)
#   Rscript wikidata/R/05b_reconcile.R --refresh              # ignore cached API responses
#
# Strategy:
#   persons:
#     1. Stortinget open API (data.stortinget.no) -> perid -> Wikidata P3072 (Stortinget biography ID)
#        Also caches foedselsdato (DOB) for Brønnøysundregistrene /roller disambiguation.
#   orgs:
#     1. Local variant propagation via norm_org_core() from already-matched orgs
#     2. Direct 9-digit org_number (from history.csv / mapping_context_orgs.csv) -> Wikidata P2333
#     3. Brønnøysundregistrene Enhetsregisteret (data.brreg.no, skipping foreign legal forms, with
#        /underenheter fallback and /enheter/{orgnr}/roller DOB+name disambiguation) -> Wikidata P2333
#     4. Wikidata wbsearchentities (nb, or en-first for foreign orgs) + wbgetentities scoring
#   bodies:
#     1. Wikidata wbsearchentities on "<organisation> <body>" (normalising Norwegian council forms)
#        + wbgetentities verification against parent org_qid (P361/P749/P1001/P131)
#     2. Generic internal bodies (styret, valgkomiteen, ...) with no Wikidata item flagged as no_item
#   roles:
#     1. Exact match against P39 role labels already seen in wikidata/data/wikidata/statements.csv
#     2. Wikidata wbsearchentities (nb on role_key, fallback en) + wbgetentities check (position/occupation/role)
#     Also repairs rows stuck in needs_review (e.g. status="matched" with empty qid).
#
# Outputs:
#   wikidata/data/reconcile_suggestions_persons.csv
#   wikidata/data/reconcile_suggestions_orgs.csv
#   wikidata/data/reconcile_suggestions_bodies.csv
#   wikidata/data/reconcile_suggestions_roles.csv
#   wikidata/cache/reconcile/*.json  (resumable API cache)
#
# Safe by design: never overwrites rows in mapping/*.csv that are already matched, no_item, or skip.

source(file.path("wikidata", "R", "config.R"))
suppressPackageStartupMessages(library(httr2))

args <- commandArgs(trailingOnly = TRUE)
has_flag <- function(name) name %in% args
arg_val  <- function(name, default = NULL) {
  i <- match(name, args)
  if (is.na(i) || i >= length(args)) default else args[i + 1]
}

only_tables     <- strsplit(arg_val("--only", "persons,orgs,bodies,roles"), ",", fixed = TRUE)[[1]]
do_apply        <- has_flag("--apply")
do_apply_noitem <- has_flag("--apply-no-item")
offline         <- has_flag("--offline")
refresh         <- has_flag("--refresh")
max_api         <- suppressWarnings(as.integer(arg_val("--max", "1000000")))
if (is.na(max_api) || max_api < 0L) max_api <- 1000000L
min_disc        <- suppressWarnings(as.integer(arg_val("--min-disclosures", "1")))
if (is.na(min_disc) || min_disc < 1L) min_disc <- 1L

dir.create(WD$reconcile_cache_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(WD$data_dir, recursive = TRUE, showWarnings = FALSE)

# ---- persistent JSON cache -----------------------------------------------------------------
load_cache <- function(name) {
  p <- file.path(WD$reconcile_cache_dir, paste0(name, ".json"))
  if (!refresh && file.exists(p)) {
    tryCatch(fromJSON(p, simplifyVector = FALSE), error = function(e) list())
  } else {
    list()
  }
}

save_cache <- function(name, obj) {
  p <- file.path(WD$reconcile_cache_dir, paste0(name, ".json"))
  write_json(obj, p, auto_unbox = TRUE, pretty = FALSE)
}

# ---- HTTP helpers --------------------------------------------------------------------------
strip_uri <- function(x) {
  sub("^http://www\\.wikidata\\.org/(entity|prop/direct)/", "", x)
}

http_get_json <- function(url, query = list(), pause = 0.15) {
  for (attempt in 1:4) {
    resp <- tryCatch(
      request(url) |>
        req_url_query(!!!query) |>
        req_headers(Accept = "application/json", `User-Agent` = WD$user_agent) |>
        req_timeout(45) |>
        req_error(is_error = function(r) FALSE) |>
        req_perform(),
      error = function(e) e
    )
    if (inherits(resp, "error")) {
      Sys.sleep(2 * attempt)
      next
    }
    st <- resp_status(resp)
    if (st == 200) {
      if (pause > 0) Sys.sleep(pause)
      return(fromJSON(resp_body_string(resp), simplifyVector = FALSE))
    }
    if (st %in% c(429, 500, 502, 503, 504)) {
      wait <- suppressWarnings(as.numeric(resp_header(resp, "Retry-After"))) %||% (5 * attempt)
      if (is.na(wait)) wait <- 5 * attempt
      cat(sprintf("  HTTP %d from %s, waiting %ds...\n", st, url, wait))
      Sys.sleep(wait)
      next
    }
    return(NULL)
  }
  NULL
}

wdqs_query <- function(query) {
  for (attempt in 1:4) {
    resp <- tryCatch(
      request(WD$wdqs_endpoint) |>
        req_headers(Accept = "application/sparql-results+json", `User-Agent` = WD$user_agent) |>
        req_body_form(query = query) |>
        req_timeout(120) |>
        req_error(is_error = function(r) FALSE) |>
        req_perform(),
      error = function(e) e
    )
    if (inherits(resp, "error")) {
      Sys.sleep(5 * attempt)
      next
    }
    st <- resp_status(resp)
    if (st == 200) {
      Sys.sleep(1)
      res <- fromJSON(resp_body_string(resp), simplifyVector = FALSE)
      vars <- unlist(res$head$vars)
      rows <- res$results$bindings
      if (length(rows) == 0) {
        return(as.data.table(setNames(replicate(length(vars), character(), simplify = FALSE), vars)))
      }
      return(rbindlist(lapply(rows, function(b) {
        lapply(setNames(vars, vars), function(v) b[[v]]$value %||% NA_character_)
      })))
    }
    if (st %in% c(429, 500, 502, 503, 504)) {
      wait <- suppressWarnings(as.numeric(resp_header(resp, "Retry-After"))) %||% (10 * attempt)
      if (is.na(wait)) wait <- 10 * attempt
      cat(sprintf("  WDQS HTTP %d, waiting %ds...\n", st, wait))
      Sys.sleep(wait)
      next
    }
    warning("WDQS query failed (HTTP ", st, "): ", substr(resp_body_string(resp), 1, 300))
    return(data.table())
  }
  data.table()
}

# ---- Stortinget open API (perid + foedselsdato) & Wikidata P3072 ---------------------------
parse_ms_date <- function(x) {
  if (is.null(x) || is.na(x) || !nzchar(x)) return("")
  m <- regmatches(x, regexec("/Date\\((-?[0-9]+)([+-][0-9]{2})([0-9]{2})?\\)/", x))[[1]]
  if (length(m) < 2) return("")
  ms <- as.numeric(m[2])
  off_h <- if (length(m) >= 3 && nzchar(m[3])) as.numeric(m[3]) else 0
  off_m <- if (length(m) >= 4 && nzchar(m[4])) as.numeric(m[4]) else 0
  off_s <- sign(off_h) * (abs(off_h) * 3600 + off_m * 60)
  format(as.POSIXct(ms / 1000 + off_s, origin = "1970-01-01", tz = "UTC"), "%Y-%m-%d")
}

stortinget_cache <- load_cache("stortinget_persons")
stortinget_dirty <- FALSE

load_stortinget_persons <- function() {
  if (length(stortinget_cache) == 0 && !offline) {
    seen <- list()
    add_entry <- function(raw) {
      pid <- as.character(raw$id %||% "")
      if (!nzchar(pid) || pid %in% names(seen)) return()
      seen[[pid]] <<- list(
        perid     = pid,
        fornavn   = as.character(raw$fornavn %||% ""),
        etternavn = as.character(raw$etternavn %||% ""),
        dob       = parse_ms_date(as.character(raw$foedselsdato %||% ""))
      )
    }
    for (per in WD$stortinget_periods) {
      r_rep <- http_get_json(paste0(WD$stortinget_api, "/representanter"),
                             query = list(stortingsperiodeid = per, vararepresentanter = "true", format = "json"),
                             pause = 0.2)
      if (!is.null(r_rep$representanter_liste)) for (x in r_rep$representanter_liste) add_entry(x)
      r_gov <- http_get_json(paste0(WD$stortinget_api, "/regjering"),
                             query = list(stortingsperiodeid = per, format = "json"),
                             pause = 0.2)
      if (!is.null(r_gov)) {
        k <- grep("_liste$", names(r_gov), value = TRUE)
        if (length(k)) for (x in r_gov[[k[1]]]) add_entry(x)
      }
    }
    if (length(seen) > 0) {
      stortinget_cache <<- seen
      save_cache("stortinget_persons", stortinget_cache)
    }
  }
  if (length(stortinget_cache) == 0) {
    return(data.table(perid = character(), fornavn = character(), etternavn = character(),
                      dob = character(), name_key = character()))
  }
  dt <- rbindlist(lapply(stortinget_cache, as.data.table), fill = TRUE)
  dt[, name_key := norm_text(paste(etternavn, fornavn))]
  unique(dt, by = "perid")
}

# Strip "(Party, County)" suffix from register person string "Etternavn, Fornavn (H, Oslo)"
parse_register_person <- function(p) {
  clean <- trimws(sub("\\s*\\([^)]*\\)\\s*$", "", p))
  parts <- strsplit(clean, ",", fixed = TRUE)[[1]]
  etternavn <- if (length(parts) >= 1) trimws(parts[1]) else clean
  fornavn   <- if (length(parts) >= 2) trimws(parts[2]) else ""
  list(etternavn = etternavn, fornavn = fornavn, name_key = norm_text(paste(etternavn, fornavn)))
}

p3072_cache <- load_cache("wd_p3072")
p3072_dirty <- FALSE

lookup_p3072_batch <- function(perids) {
  perids <- unique(perids[nzchar(perids)])
  todo <- setdiff(perids, names(p3072_cache))
  if (length(todo) > 0 && !offline) {
    batches <- split(todo, ceiling(seq_along(todo) / 150))
    for (bi in seq_along(batches)) {
      ids <- batches[[bi]]
      vals <- paste(sprintf('"%s"', ids), collapse = " ")
      q <- sprintf('SELECT ?perid ?item ?itemLabel WHERE {
  VALUES ?perid { %s }
  ?item wdt:P3072 ?perid .
  SERVICE wikibase:label { bd:serviceParam wikibase:language "nb,nn,en". }
}', vals)
      res <- wdqs_query(q)
      for (id in ids) p3072_cache[[id]] <<- list()
      if (nrow(res) > 0) {
        res[, qid := strip_uri(item)]
        for (id in unique(res$perid)) {
          sub <- res[perid == id]
          p3072_cache[[id]] <<- lapply(seq_len(nrow(sub)), function(k) {
            list(qid = sub$qid[k], label = sub$itemLabel[k])
          })
        }
      }
      p3072_dirty <<- TRUE
    }
    save_cache("wd_p3072", p3072_cache)
    p3072_dirty <<- FALSE
  }
  p3072_cache
}

# ---- Brønnøysundregistrene (Enhetsregisteret + underenheter + roller) ----------------------
brreg_cache <- load_cache("brreg_enheter")
brreg_dirty <- FALSE
roller_cache <- load_cache("brreg_roller")
roller_dirty <- FALSE

brreg_search <- function(name) {
  key <- norm_text(name)
  if (!nzchar(key)) return(list())
  if (key %in% names(brreg_cache)) return(brreg_cache[[key]])
  if (offline) return(NULL)
  url <- paste0(WD$brreg_api, "/enheter")
  res <- http_get_json(url, query = list(navn = name, size = 5), pause = 0.12)
  hits <- list()
  if (!is.null(res) && !is.null(res$`_embedded`) && !is.null(res$`_embedded`$enheter)) {
    hits <- lapply(res$`_embedded`$enheter, function(e) {
      list(
        orgnr     = as.character(e$organisasjonsnummer %||% ""),
        navn      = as.character(e$navn %||% ""),
        orgform   = as.character((e$organisasjonsform$kode) %||% ""),
        kommune   = as.character((e$forretningsadresse$kommune) %||% (e$postadresse$kommune) %||% ""),
        naering   = as.character((e$naeringskode1$beskrivelse) %||% ""),
        konkurs   = isTRUE(e$konkurs),
        avvikling = isTRUE(e$underAvvikling)
      )
    })
  }
  # Fallback to /underenheter for ENKs and sub-units when /enheter returns nothing
  if (length(hits) == 0) {
    res_u <- http_get_json(paste0(WD$brreg_api, "/underenheter"),
                           query = list(navn = name, size = 5), pause = 0.12)
    if (!is.null(res_u) && !is.null(res_u$`_embedded`) && !is.null(res_u$`_embedded`$underenheter)) {
      hits <- lapply(res_u$`_embedded`$underenheter, function(e) {
        list(
          orgnr     = as.character(e$overordnetEnhet %||% e$organisasjonsnummer %||% ""),
          navn      = as.character(e$navn %||% ""),
          orgform   = as.character((e$organisasjonsform$kode) %||% "BEDR"),
          kommune   = as.character((e$beliggenhetsadresse$kommune) %||% (e$postadresse$kommune) %||% ""),
          naering   = as.character((e$naeringskode1$beskrivelse) %||% ""),
          konkurs   = FALSE,
          avvikling = FALSE
        )
      })
    }
  }
  brreg_cache[[key]] <<- hits
  brreg_dirty <<- TRUE
  hits
}

brreg_roller <- function(orgnr) {
  if (!grepl("^[0-9]{9}$", orgnr)) return(list())
  if (orgnr %in% names(roller_cache)) return(roller_cache[[orgnr]])
  if (offline) return(NULL)
  res <- http_get_json(paste0(WD$brreg_api, "/enheter/", orgnr, "/roller"), pause = 0.12)
  roles_out <- list()
  if (!is.null(res) && !is.null(res$rollegrupper)) {
    for (rg in res$rollegrupper) {
      if (is.null(rg$roller)) next
      for (rl in rg$roller) {
        p <- rl$person
        if (is.null(p) || is.null(p$navn)) next
        roles_out[[length(roles_out) + 1L]] <- list(
          code       = as.character((rl$type$kode) %||% ""),
          desc       = as.character((rl$type$beskrivelse) %||% ""),
          dob        = as.character(p$fodselsdato %||% ""),
          fornavn    = as.character(p$navn$fornavn %||% ""),
          mellomnavn = as.character(p$navn$mellomnavn %||% ""),
          etternavn  = as.character(p$navn$etternavn %||% ""),
          fratraadt  = isTRUE(rl$fratraadt)
        )
      }
    }
  }
  roller_cache[[orgnr]] <<- roles_out
  roller_dirty <<- TRUE
  roles_out
}

# Match a set of register person records (list of etternavn, fornavn, dob) against a Brreg /roller response
match_person_in_roller <- function(reg_persons, roller_list) {
  if (is.null(roller_list) || length(roller_list) == 0 || length(reg_persons) == 0) return(NULL)
  for (rp in reg_persons) {
    rp_last <- norm_text(rp$etternavn)
    rp_first1 <- strsplit(norm_text(rp$fornavn), " ", fixed = TRUE)[[1]][1] %||% ""
    rp_dob <- rp$dob %||% ""
    for (rl in roller_list) {
      rl_last <- norm_text(rl$etternavn)
      if (!nzchar(rp_last) || rl_last != rp_last) next
      # Strongest signal: exact DOB + surname
      if (nzchar(rp_dob) && nzchar(rl$dob) && rp_dob == rl$dob) {
        return(list(method = "dob_exact", role_code = rl$code, role_desc = rl$desc, fratraadt = rl$fratraadt))
      }
      # Fallback when DOB missing: exact surname + first given name token
      rl_first1 <- strsplit(norm_text(rl$fornavn), " ", fixed = TRUE)[[1]][1] %||% ""
      if (!nzchar(rp_dob) && nzchar(rp_first1) && rp_first1 == rl_first1) {
        return(list(method = "name_exact", role_code = rl$code, role_desc = rl$desc, fratraadt = rl$fratraadt))
      }
    }
  }
  NULL
}

pick_brreg_match <- function(org_key, org_core, hits) {
  if (is.null(hits) || length(hits) == 0) return(NULL)
  dt <- rbindlist(lapply(hits, as.data.table), fill = TRUE)
  dt[, navn_norm := norm_text(navn)]
  dt[, navn_core := norm_org_core(navn)]
  dt[, active := !konkurs & !avvikling]
  # 1. Exact normalised name match
  ex <- dt[navn_norm == org_key]
  if (nrow(ex) == 1) return(list(hit = ex[1], match_type = "exact"))
  if (nrow(ex) > 1 && sum(ex$active) == 1) return(list(hit = ex[active == TRUE][1], match_type = "exact"))
  # 2. Exact core name match (only when core has >= 4 chars and uniquely identifies an active unit)
  if (nchar(org_core) >= 4) {
    co <- dt[navn_core == org_core]
    if (nrow(co) == 1) return(list(hit = co[1], match_type = "core"))
    if (nrow(co) > 1 && sum(co$active) == 1) return(list(hit = co[active == TRUE][1], match_type = "core"))
  }
  NULL
}

# ---- Wikidata P2333 (Norwegian org number) batch lookup ------------------------------------
p2333_cache <- load_cache("wd_p2333")
p2333_dirty <- FALSE

lookup_p2333_batch <- function(orgnrs) {
  orgnrs <- unique(orgnrs[grepl("^[0-9]{9}$", orgnrs)])
  todo <- setdiff(orgnrs, names(p2333_cache))
  if (length(todo) > 0 && !offline) {
    batches <- split(todo, ceiling(seq_along(todo) / 150))
    for (bi in seq_along(batches)) {
      ids <- batches[[bi]]
      vals <- paste(sprintf('"%s"', ids), collapse = " ")
      q <- sprintf('SELECT ?orgnr ?item ?itemLabel WHERE {
  VALUES ?orgnr { %s }
  ?item wdt:P2333 ?orgnr .
  SERVICE wikibase:label { bd:serviceParam wikibase:language "nb,nn,en". }
}', vals)
      res <- wdqs_query(q)
      # Record every queried orgnr (including empty hits) so we don't re-query misses
      for (id in ids) p2333_cache[[id]] <<- list()
      if (nrow(res) > 0) {
        res[, qid := strip_uri(item)]
        for (id in unique(res$orgnr)) {
          sub <- res[orgnr == id]
          p2333_cache[[id]] <<- lapply(seq_len(nrow(sub)), function(k) {
            list(qid = sub$qid[k], label = sub$itemLabel[k])
          })
        }
      }
      p2333_dirty <<- TRUE
    }
    save_cache("wd_p2333", p2333_cache)
    p2333_dirty <<- FALSE
  }
  p2333_cache
}

# ---- Wikidata wbsearchentities + WDQS metadata enrichment ----------------------------------
wd_search_cache <- list(
  nb = load_cache("wd_search_nb"),
  en = load_cache("wd_search_en")
)
wd_search_dirty <- c(nb = FALSE, en = FALSE)

wd_search <- function(query, lang = "nb") {
  key <- norm_text(query)
  if (!nzchar(key)) return(list())
  if (key %in% names(wd_search_cache[[lang]])) return(wd_search_cache[[lang]][[key]])
  if (offline) return(NULL)
  res <- http_get_json(WD$wd_api, query = list(
    action = "wbsearchentities",
    search = query,
    language = lang,
    uselang = lang,
    type = "item",
    limit = 5,
    format = "json"
  ), pause = 0.25)
  hits <- list()
  if (!is.null(res) && !is.null(res$search)) {
    hits <- lapply(res$search, function(s) {
      list(
        qid         = as.character(s$id %||% ""),
        label       = as.character(s$label %||% ""),
        description = as.character(s$description %||% ""),
        match_text  = as.character((s$match$text) %||% "")
      )
    })
  }
  wd_search_cache[[lang]][[key]] <<- hits
  wd_search_dirty[[lang]] <<- TRUE
  hits
}

meta_cache <- load_cache("wd_entity_meta")
meta_dirty <- FALSE
class_cache <- load_cache("wd_p31_classes")
class_dirty <- FALSE

extract_claim_qids <- function(claims, prop) {
  cs <- claims[[prop]]
  if (is.null(cs)) return(character())
  unique(unlist(lapply(cs, function(c) {
    v <- c$mainsnak$datavalue$value
    if (is.list(v) && !is.null(v$id)) as.character(v$id) else NULL
  })))
}

extract_claim_strings <- function(claims, prop) {
  cs <- claims[[prop]]
  if (is.null(cs)) return(character())
  unique(unlist(lapply(cs, function(c) {
    v <- c$mainsnak$datavalue$value
    if (is.character(v)) v else NULL
  })))
}

# Classify unique P31 classes via a small, fast WDQS query (cached across runs).
classify_p31_classes <- function(p31_ids) {
  p31_ids <- unique(p31_ids[grepl("^Q[0-9]+$", p31_ids)])
  todo <- setdiff(p31_ids, names(class_cache))
  if (length(todo) > 0 && !offline) {
    # Known fast-path classes so common items don't even need WDQS
    KNOWN_ORG <- c("Q43229", "Q4830453", "Q783794", "Q6881511", "Q891723", "Q163740",
                   "Q157031", "Q7278", "Q327333", "Q755707", "Q15911314", "Q178790",
                   "Q22687", "Q167037", "Q484652", "Q7210356", "Q1156831", "Q2659904")
    KNOWN_ROLE <- c("Q4164871", "Q12737077", "Q214339", "Q28640", "Q294414", "Q4164871")
    batches <- split(todo, ceiling(seq_along(todo) / 60))
    for (bi in seq_along(batches)) {
      ids <- batches[[bi]]
      vals <- paste0("wd:", ids, collapse = " ")
      q <- sprintf('SELECT ?cls
  (EXISTS { ?cls wdt:P279* wd:Q43229 } AS ?isOrg)
  (EXISTS { ?cls wdt:P279* wd:Q4167410 } AS ?isDisambig)
  (EXISTS { ?cls wdt:P279* wd:Q4164871 } AS ?isPos)
  (EXISTS { ?cls wdt:P279* wd:Q12737077 } AS ?isOcc)
  (EXISTS { ?cls wdt:P279* wd:Q214339 } AS ?isRol)
WHERE { VALUES ?cls { %s } }', vals)
      res <- wdqs_query(q)
      if (nrow(res) > 0) {
        res[, qid := strip_uri(cls)]
        for (k in seq_len(nrow(res))) {
          id <- res$qid[k]
          class_cache[[id]] <<- list(
            is_org      = identical(res$isOrg[k], "true") || id %in% KNOWN_ORG,
            is_disambig = identical(res$isDisambig[k], "true"),
            is_role     = identical(res$isPos[k], "true") || identical(res$isOcc[k], "true") ||
                          identical(res$isRol[k], "true") || id %in% KNOWN_ROLE
          )
        }
      } else {
        for (id in ids) {
          class_cache[[id]] <<- list(
            is_org = id %in% KNOWN_ORG, is_disambig = id == "Q4167410", is_role = id %in% KNOWN_ROLE
          )
        }
      }
      class_dirty <<- TRUE
    }
    save_cache("wd_p31_classes", class_cache)
    class_dirty <<- FALSE
  }
  class_cache
}

fetch_entity_meta <- function(qids) {
  qids <- unique(qids[grepl("^Q[0-9]+$", qids)])
  todo <- setdiff(qids, names(meta_cache))
  if (length(todo) > 0 && !offline) {
    batches <- split(todo, ceiling(seq_along(todo) / 50))
    raw_p31 <- character()
    for (bi in seq_along(batches)) {
      ids <- batches[[bi]]
      res <- http_get_json(WD$wd_api, query = list(
        action = "wbgetentities",
        ids = paste(ids, collapse = "|"),
        props = "labels|descriptions|aliases|claims",
        languages = "nb|nn|en",
        format = "json"
      ), pause = 0.25)
      ents <- if (!is.null(res)) res$entities else NULL
      for (id in ids) {
        e <- if (!is.null(ents)) ents[[id]] else NULL
        if (is.null(e) || !is.null(e$missing)) {
          meta_cache[[id]] <<- list(missing = TRUE)
          next
        }
        cl <- e$claims %||% list()
        p31 <- extract_claim_qids(cl, "P31")
        p17 <- extract_claim_qids(cl, "P17")
        orgnr <- extract_claim_strings(cl, "P2333")
        parents <- unique(c(extract_claim_qids(cl, "P361"), extract_claim_qids(cl, "P749"),
                            extract_claim_qids(cl, "P1001"), extract_claim_qids(cl, "P131")))
        al <- unique(unlist(lapply(c("nb", "nn", "en"), function(lg) {
          a <- e$aliases[[lg]]
          if (is.null(a)) character() else vapply(a, function(x) as.character(x$value %||% ""), "")
        })))
        raw_p31 <- c(raw_p31, p31)
        meta_cache[[id]] <<- list(
          label_nb    = as.character((e$labels$nb$value) %||% (e$labels$nn$value) %||% ""),
          label_en    = as.character((e$labels$en$value) %||% ""),
          desc_nb     = as.character((e$descriptions$nb$value) %||% (e$descriptions$nn$value) %||% ""),
          desc_en     = as.character((e$descriptions$en$value) %||% ""),
          orgnr       = if (length(orgnr)) orgnr[1] else "",
          p31         = p31,
          is_human    = "Q5" %in% p31,
          is_norway   = "Q20" %in% p17,
          parents     = parents,
          aliases     = al
        )
      }
      meta_dirty <<- TRUE
      if (bi %% 5L == 0L) { save_cache("wd_entity_meta", meta_cache); meta_dirty <<- FALSE }
    }
    # Classify all P31 classes seen and attach boolean flags
    cls <- classify_p31_classes(raw_p31)
    for (id in todo) {
      m <- meta_cache[[id]]
      if (is.null(m) || isTRUE(m$missing)) next
      p31 <- unlist(m$p31)
      m$is_org      <- any(vapply(p31, function(c) isTRUE(cls[[c]]$is_org), FALSE))
      m$is_disambig <- any(vapply(p31, function(c) isTRUE(cls[[c]]$is_disambig), FALSE)) || ("Q4167410" %in% p31)
      m$is_role     <- any(vapply(p31, function(c) isTRUE(cls[[c]]$is_role), FALSE))
      meta_cache[[id]] <<- m
    }
    save_cache("wd_entity_meta", meta_cache)
    meta_dirty <<- FALSE
  }
  meta_cache
}

flush_caches <- function() {
  if (brreg_dirty) { save_cache("brreg_enheter", brreg_cache); brreg_dirty <<- FALSE }
  if (roller_dirty) { save_cache("brreg_roller", roller_cache); roller_dirty <<- FALSE }
  if (p2333_dirty) { save_cache("wd_p2333", p2333_cache); p2333_dirty <<- FALSE }
  if (p3072_dirty) { save_cache("wd_p3072", p3072_cache); p3072_dirty <<- FALSE }
  for (lg in c("nb", "en")) {
    if (wd_search_dirty[[lg]]) {
      save_cache(paste0("wd_search_", lg), wd_search_cache[[lg]])
      wd_search_dirty[[lg]] <<- FALSE
    }
  }
  if (meta_dirty) { save_cache("wd_entity_meta", meta_cache); meta_dirty <<- FALSE }
  if (class_dirty) { save_cache("wd_p31_classes", class_cache); class_dirty <<- FALSE }
}
on.exit(flush_caches(), add = TRUE)

# ---- helper to apply high-confidence matches safely ----------------------------------------
apply_matches <- function(table_name, keys, suggestions, apply_no_item = FALSE) {
  path <- file.path(WD$mapping_dir, paste0(table_name, ".csv"))
  m <- fread(path, encoding = "UTF-8", colClasses = "character", na.strings = NULL)
  m[, .eff := effective_status(m)]

  to_match <- suggestions[confidence == "high" & grepl("^Q[0-9]+$", suggested_qid)]
  n_matched <- 0L
  if (nrow(to_match) > 0) {
    idx <- m[to_match, on = keys, which = TRUE]
    for (k in seq_len(nrow(to_match))) {
      ri <- idx[k]
      if (is.na(ri)) next
      if (!m$.eff[ri] %in% c("unreviewed", "needs_review")) next
      m[ri, `:=`(qid = to_match$suggested_qid[k],
                 status = "matched",
                 note = fifelse(nzchar(note), note, paste0("auto:", to_match$method[k])))]
      n_matched <- n_matched + 1L
    }
  }

  n_noitem <- 0L
  if (apply_no_item && "suggested_status" %in% names(suggestions)) {
    to_no <- suggestions[suggested_status == "no_item"]
    if (nrow(to_no) > 0) {
      idx <- m[to_no, on = keys, which = TRUE]
      for (k in seq_len(nrow(to_no))) {
        ri <- idx[k]
        if (is.na(ri)) next
        if (!m$.eff[ri] %in% c("unreviewed", "needs_review")) next
        m[ri, `:=`(status = "no_item",
                   note = fifelse(nzchar(note), note, paste0("auto:", to_no$method[k])))]
        n_noitem <- n_noitem + 1L
      }
    }
  }

  m[, .eff := NULL]
  setorderv(m, keys)
  fwrite(m, path)
  cat(sprintf("  Applied to %s.csv: %d matched%s\n", table_name, n_matched,
              if (apply_no_item) sprintf(", %d no_item", n_noitem) else ""))
}

# Load Stortinget API population once (used by persons P3072 matching & orgs /roller disambiguation)
st_pop <- if (any(c("persons", "orgs") %in% only_tables)) load_stortinget_persons() else data.table()

# ============================================================================================
# 0. PERSONS (Stortinget perid -> Wikidata P3072)
# ============================================================================================
if ("persons" %in% only_tables) {
  cat("=== Reconciling persons ===\n")
  persons <- fread(file.path(WD$mapping_dir, "persons.csv"), encoding = "UTF-8", colClasses = "character", na.strings = NULL)
  persons[, eff := effective_status(persons)]
  todo <- persons[eff %in% c("unreviewed", "needs_review"), .(person)]
  if (nrow(todo) == 0) {
    cat("  All persons already matched.\n")
  } else {
    todo[, `:=`(stortinget_id = "", dob = "", suggested_qid = "", suggested_label = "",
                confidence = "", method = "")]
    if (nrow(st_pop) > 0) {
      pop_uniq <- st_pop[, .(n = .N, perid = perid[1], dob = dob[1]), by = name_key][n == 1L]
      for (i in seq_len(nrow(todo))) {
        parsed <- parse_register_person(todo$person[i])
        m <- pop_uniq[name_key == parsed$name_key]
        if (nrow(m) == 1) todo[i, `:=`(stortinget_id = m$perid[1], dob = m$dob[1])]
      }
      perids <- todo[nzchar(stortinget_id), stortinget_id]
      if (length(perids) > 0) {
        p3072 <- lookup_p3072_batch(perids)
        for (i in which(nzchar(todo$stortinget_id))) {
          hits <- p3072[[todo$stortinget_id[i]]]
          if (length(hits) == 1) {
            todo[i, `:=`(suggested_qid = hits[[1]]$qid, suggested_label = hits[[1]]$label,
                         confidence = "high", method = paste0("stortinget+p3072:", stortinget_id))]
          } else if (length(hits) > 1) {
            todo[i, `:=`(suggested_qid = hits[[1]]$qid, suggested_label = hits[[1]]$label,
                         confidence = "medium", method = paste0("stortinget+p3072_multi:", stortinget_id))]
          }
        }
      }
    }
    out_pers <- file.path(WD$data_dir, "reconcile_suggestions_persons.csv")
    fwrite(todo, out_pers)
    cat(sprintf("  Persons summary: %d checked | high=%d, medium=%d, none=%d -> %s\n",
                nrow(todo), todo[confidence == "high", .N], todo[confidence == "medium", .N],
                todo[confidence == "", .N], out_pers))
    if (do_apply) apply_matches("persons", "person", todo)
  }
}

# ============================================================================================
# 1. ORGANISATIONS
# ============================================================================================
if ("orgs" %in% only_tables) {
  cat("=== Reconciling orgs ===\n")
  orgs <- fread(file.path(WD$mapping_dir, "orgs.csv"), encoding = "UTF-8", colClasses = "character", na.strings = NULL)
  orgs[, eff := effective_status(orgs)]
  ctx_path <- file.path(WD$data_dir, "mapping_context_orgs.csv")
  ctx <- if (file.exists(ctx_path)) fread(ctx_path, encoding = "UTF-8", colClasses = "character") else data.table()
  if (!"org_number" %in% names(ctx)) ctx[, org_number := ""]
  if (!"org_core" %in% names(ctx)) ctx[, org_core := norm_org_core(organisation)]
  if (!"n_disclosures" %in% names(ctx)) ctx[, n_disclosures := "1"]

  todo <- merge(orgs[eff %in% c("unreviewed", "needs_review"), .(org_key, organisation)],
                ctx[, .(org_key, org_core, org_number, n_disclosures = as.integer(n_disclosures), sections)],
                by = "org_key", all.x = TRUE)
  todo[is.na(org_core) | !nzchar(org_core), org_core := norm_org_core(organisation)]
  todo[is.na(org_number), org_number := ""]
  todo[is.na(n_disclosures), n_disclosures := 0L]
  todo[is.na(sections), sections := ""]
  todo <- todo[n_disclosures >= min_disc]
  setorder(todo, -n_disclosures, org_key)

  todo[, `:=`(suggested_qid = "", suggested_label = "", suggested_desc = "",
              confidence = "", method = "",
              is_foreign = is_foreign_org(organisation),
              brreg_orgnr = org_number, brreg_name = "", brreg_orgform = "", brreg_kommune = "",
              roller_verified = FALSE, roller_role = "",
              alt_candidates = "")]

  # Map each org_key to its associated representatives (with DOB from Stortinget API) for /roller disambiguation
  org_persons <- list()
  if (file.exists(WD$history_csv)) {
    hist_o <- fread(WD$history_csv, encoding = "UTF-8", colClasses = "character",
                    select = c("person", "section", "organisation", "held_via", "share_percent"))
    pop_dob <- if (nrow(st_pop) > 0) setNames(st_pop$dob, st_pop$name_key) else character()
    # Skip §9 retail holdings (< 1%) for /roller checks (won't hold governance roles in ASA)
    hist_o[, pct_num := suppressWarnings(as.numeric(gsub(",", ".", share_percent)))]
    hist_o[, skip_roller := (section == "§9" & !is.na(pct_num) & pct_num < 1)]
    ho_long <- rbind(
      hist_o[!skip_roller & nzchar(organisation), .(org_key = norm_text(organisation), person)],
      hist_o[nzchar(held_via), .(org_key = norm_text(held_via), person)]
    )
    ho_long <- unique(ho_long[nzchar(org_key)])
    if (nrow(ho_long) > 0) {
      by_org <- split(ho_long$person, ho_long$org_key)
      org_persons <- lapply(by_org, function(ps) {
        lapply(unique(ps), function(p) {
          pr <- parse_register_person(p)
          pr$dob <- if (pr$name_key %in% names(pop_dob)) pop_dob[[pr$name_key]] else ""
          pr
        })
      })
    }
  }

  # Stage 1: local variant propagation from already-matched orgs
  matched_orgs <- orgs[eff == "matched", .(org_key, qid, org_core = norm_org_core(organisation))]
  core_map <- matched_orgs[nchar(org_core) >= 3, .(qids = list(unique(qid)), n_q = uniqueN(qid)), by = org_core]
  for (i in seq_len(nrow(todo))) {
    cm <- core_map[org_core == todo$org_core[i]]
    if (nrow(cm) == 1 && cm$n_q[1] == 1L) {
      todo[i, `:=`(suggested_qid = cm$qids[[1]][1], confidence = "high", method = "variant")]
    }
  }
  cat(sprintf("  Stage 1 (local variants): %d matched\n", todo[confidence == "high", .N]))

  # Stage 2: direct org_number -> Wikidata P2333
  has_num <- todo[confidence == "" & grepl("^[0-9]{9}$", brreg_orgnr)]
  if (nrow(has_num) > 0) {
    p2333 <- lookup_p2333_batch(has_num$brreg_orgnr)
    for (i in which(todo$confidence == "" & grepl("^[0-9]{9}$", todo$brreg_orgnr))) {
      hits <- p2333[[todo$brreg_orgnr[i]]]
      if (length(hits) == 1) {
        todo[i, `:=`(suggested_qid = hits[[1]]$qid, suggested_label = hits[[1]]$label,
                     confidence = "high", method = paste0("p2333:", brreg_orgnr))]
      } else if (length(hits) > 1) {
        todo[i, `:=`(suggested_qid = hits[[1]]$qid, suggested_label = hits[[1]]$label,
                     confidence = "medium", method = paste0("p2333_multi:", brreg_orgnr),
                     alt_candidates = paste(vapply(hits, function(h) paste0(h$qid, ":", h$label), ""), collapse = " | "))]
      }
    }
  }
  cat(sprintf("  Stage 2 (direct P2333):   %d total high\n", todo[confidence == "high", .N]))

  # Stage 3: Brønnøysundregistrene (skipping foreign legal forms; /roller disambiguation on ties) -> P2333
  need_brreg <- which(todo$confidence == "" & !grepl("^[0-9]{9}$", todo$brreg_orgnr) & !todo$is_foreign)
  api_used <- 0L
  roller_hits <- 0L
  new_orgnrs <- character()
  for (i in need_brreg) {
    if (api_used >= max_api) break
    was_cached <- todo$org_key[i] %in% names(brreg_cache)
    hits <- brreg_search(todo$organisation[i])
    if (!was_cached && !offline) api_used <- api_used + 1L
    if (is.null(hits) || length(hits) == 0) next
    m <- pick_brreg_match(todo$org_key[i], todo$org_core[i], hits)
    if (!is.null(m)) {
      h <- m$hit
      todo[i, `:=`(brreg_orgnr = h$orgnr, brreg_name = h$navn,
                   brreg_orgform = h$orgform, brreg_kommune = h$kommune)]
      new_orgnrs <- c(new_orgnrs, h$orgnr)
    } else if (length(hits) > 0 && !is.null(org_persons[[todo$org_key[i]]])) {
      # Ambiguous Brreg hits: check /enheter/{orgnr}/roller for the representative's DOB + name
      reg_ps <- org_persons[[todo$org_key[i]]]
      matched_cands <- list()
      for (h in hits) {
        if (!grepl("^[0-9]{9}$", h$orgnr)) next
        rl <- brreg_roller(h$orgnr)
        rm <- match_person_in_roller(reg_ps, rl)
        if (!is.null(rm)) matched_cands[[length(matched_cands) + 1L]] <- list(hit = h, rm = rm)
      }
      if (length(matched_cands) == 1L) {
        h <- matched_cands[[1]]$hit
        rm <- matched_cands[[1]]$rm
        todo[i, `:=`(brreg_orgnr = h$orgnr, brreg_name = h$navn,
                     brreg_orgform = h$orgform, brreg_kommune = h$kommune,
                     roller_verified = TRUE,
                     roller_role = paste0(rm$role_code, if (isTRUE(rm$fratraadt)) " (fratraadt)" else ""))]
        new_orgnrs <- c(new_orgnrs, h$orgnr)
        roller_hits <- roller_hits + 1L
      }
    }
    if (api_used > 0L && api_used %% 25L == 0L) flush_caches()
  }
  flush_caches()

  if (length(new_orgnrs) > 0) {
    p2333 <- lookup_p2333_batch(new_orgnrs)
    for (i in need_brreg) {
      nr <- todo$brreg_orgnr[i]
      if (!grepl("^[0-9]{9}$", nr)) next
      hits <- p2333[[nr]]
      pref <- if (isTRUE(todo$roller_verified[i])) "brreg_roller+p2333:" else "brreg+p2333:"
      if (length(hits) == 1) {
        todo[i, `:=`(suggested_qid = hits[[1]]$qid, suggested_label = hits[[1]]$label,
                     confidence = "high", method = paste0(pref, nr))]
      } else if (length(hits) > 1) {
        todo[i, `:=`(suggested_qid = hits[[1]]$qid, suggested_label = hits[[1]]$label,
                     confidence = "medium", method = paste0(pref, "multi:", nr),
                     alt_candidates = paste(vapply(hits, function(h) paste0(h$qid, ":", h$label), ""), collapse = " | "))]
      }
    }
  }
  cat(sprintf("  Stage 3 (Brreg + P2333):  %d total high (%d brreg orgnrs found, %d via /roller, %d foreign skipped)\n",
              todo[confidence == "high", .N], todo[nzchar(brreg_orgnr), .N],
              roller_hits, todo[is_foreign == TRUE, .N]))

  # Stage 4: Wikidata wbsearchentities + wbgetentities scoring for remaining orgs
  need_wd <- which(todo$confidence == "")
  cand_by_row <- vector("list", nrow(todo))
  all_cands <- character()
  api_used <- 0L
  for (i in need_wd) {
    if (api_used >= max_api) break
    q_str <- todo$organisation[i]
    lang1 <- if (isTRUE(todo$is_foreign[i])) "en" else "nb"
    lang2 <- if (lang1 == "en") "nb" else "en"
    was_cached <- norm_text(q_str) %in% names(wd_search_cache[[lang1]])
    hits <- wd_search(q_str, lang1)
    if (!was_cached && !offline) api_used <- api_used + 1L
    if (length(hits) == 0 && nzchar(todo$org_core[i]) && todo$org_core[i] != todo$org_key[i]) {
      hits <- wd_search(todo$org_core[i], lang1)
    }
    if (length(hits) == 0) {
      hits <- wd_search(q_str, lang2)
    }
    if (length(hits) > 0) {
      cand_by_row[[i]] <- hits
      all_cands <- c(all_cands, vapply(hits, `[[`, "", "qid"))
    }
    if (api_used > 0L && api_used %% 25L == 0L) flush_caches()
  }
  flush_caches()

  if (length(all_cands) > 0) {
    meta <- fetch_entity_meta(all_cands)
    for (i in need_wd) {
      hits <- cand_by_row[[i]]
      if (is.null(hits) || length(hits) == 0) next
      ok <- todo$org_key[i]
      oc <- todo$org_core[i]
      nr <- todo$brreg_orgnr[i]
      scored <- lapply(hits, function(h) {
        m <- meta[[h$qid]]
        if (is.null(m) || isTRUE(m$missing)) return(NULL)
        if (isTRUE(m$is_human) || isTRUE(m$is_disambig)) return(NULL)
        names_all <- unique(c(m$label_nb, m$label_en, h$label, unlist(m$aliases)))
        names_norm <- norm_text(names_all)
        names_core <- norm_org_core(names_all)
        exact_norm <- ok %in% names_norm
        exact_core <- nzchar(oc) && (oc %in% names_core)
        nr_match   <- nzchar(nr) && identical(m$orgnr, nr)
        sc <- 0L
        if (nr_match) sc <- sc + 50L
        if (exact_norm) sc <- sc + 30L else if (exact_core) sc <- sc + 20L
        if (isTRUE(m$is_org)) sc <- sc + 20L
        if (isTRUE(m$is_norway)) sc <- sc + 15L
        # Penalise if orgnr conflicts with Brreg
        if (nzchar(nr) && nzchar(m$orgnr %||% "") && !nr_match) sc <- sc - 40L
        list(qid = h$qid,
             label = if (nzchar(m$label_nb %||% "")) m$label_nb else (m$label_en %||% h$label),
             desc = if (nzchar(m$desc_nb %||% "")) m$desc_nb else (m$desc_en %||% h$description),
             score = sc, exact_norm = exact_norm, exact_core = exact_core,
             is_org = isTRUE(m$is_org), is_norway = isTRUE(m$is_norway), nr_match = nr_match)
      })
      scored <- Filter(Negate(is.null), scored)
      if (length(scored) == 0) next
      ord <- order(vapply(scored, `[[`, 0L, "score"), decreasing = TRUE)
      scored <- scored[ord]
      top <- scored[[1]]
      second_sc <- if (length(scored) >= 2) scored[[2]]$score else -999L
      margin <- top$score - second_sc

      conf <- "low"
      meth <- "wd_search"
      if (top$nr_match) {
        conf <- "high"; meth <- paste0("wd_p2333:", nr)
      } else if (top$is_org && top$is_norway && top$exact_norm && nchar(ok) >= 4L && margin >= 15L) {
        conf <- "high"; meth <- "wd_exact_no"
      } else if (top$is_org && top$exact_norm && length(scored) == 1L && nchar(ok) >= 4L) {
        conf <- "high"; meth <- "wd_exact_unique"
      } else if (top$score >= 35L) {
        conf <- "medium"; meth <- "wd_search"
      }
      alts <- paste(vapply(head(scored, 3), function(s) sprintf("%s:%s(%d)", s$qid, s$label, s$score), ""), collapse = " | ")
      todo[i, `:=`(suggested_qid = top$qid, suggested_label = top$label, suggested_desc = top$desc,
                   confidence = conf, method = meth, alt_candidates = alts)]
    }
  }

  out_orgs <- file.path(WD$data_dir, "reconcile_suggestions_orgs.csv")
  fwrite(todo, out_orgs)
  cat(sprintf("  Orgs summary: %d checked | high=%d, medium=%d, low=%d, none=%d -> %s\n",
              nrow(todo), todo[confidence == "high", .N], todo[confidence == "medium", .N],
              todo[confidence == "low", .N], todo[confidence == "", .N], out_orgs))
  if (do_apply) apply_matches("orgs", "org_key", todo)
}

# ============================================================================================
# 2. BODIES
# ============================================================================================
if ("bodies" %in% only_tables) {
  cat("=== Reconciling bodies ===\n")
  bodies <- fread(file.path(WD$mapping_dir, "bodies.csv"), encoding = "UTF-8", colClasses = "character", na.strings = NULL)
  bodies[, eff := effective_status(bodies)]
  ctx_path <- file.path(WD$data_dir, "mapping_context_bodies.csv")
  ctx <- if (file.exists(ctx_path)) fread(ctx_path, encoding = "UTF-8", colClasses = "character") else data.table()
  if (!"org_qid" %in% names(ctx)) ctx[, org_qid := ""]
  if (!"n_disclosures" %in% names(ctx)) ctx[, n_disclosures := "1"]

  todo <- merge(bodies[eff %in% c("unreviewed", "needs_review"), .(org_key, body_key, organisation, body)],
                ctx[, .(org_key, body_key, org_qid, n_disclosures = as.integer(n_disclosures))],
                by = c("org_key", "body_key"), all.x = TRUE)
  todo[is.na(org_qid), org_qid := ""]
  todo[is.na(n_disclosures), n_disclosures := 0L]
  todo <- todo[n_disclosures >= min_disc]
  setorder(todo, -n_disclosures, org_key, body_key)

  todo[, `:=`(suggested_qid = "", suggested_label = "", suggested_desc = "",
              suggested_status = "", confidence = "", method = "", alt_candidates = "")]

  # Build clean Norwegian search queries for bodies (e.g. "Alta kommune" + "kommunestyret" -> "Alta kommunestyre")
  body_query <- function(org, bod) {
    b <- sub("t$", "", trimws(bod)) # kommunestyret -> kommunestyre, fylkestinget -> fylkesting, bystyret -> bystyre
    if (grepl("kommune$", org, ignore.case = TRUE) && grepl("^(kommune|by)styre|formannskap", b, ignore.case = TRUE)) {
      return(paste(sub("\\s+kommune$", "", org, ignore.case = TRUE), tolower(b)))
    }
    if (grepl("fylke(skommune)?$", org, ignore.case = TRUE) && grepl("^fylkesting|fylkesutvalg", b, ignore.case = TRUE)) {
      return(paste(sub("\\s+fylke(skommune)?$", "", org, ignore.case = TRUE), tolower(b)))
    }
    paste(org, bod)
  }

  GENERIC_BODIES <- c("styret", "styre", "hovedstyret", "sentralstyret", "landsstyret",
                      "arbeidsutvalget", "valgkomiteen", "valgkomite", "kontrollkomiteen",
                      "kontrollutvalget", "representantskapet", "rådet", "interimstyret",
                      "advisory board", "forstanderskapet", "bedriftsforsamlingen")

  cand_by_row <- vector("list", nrow(todo))
  all_cands <- character()
  api_used <- 0L
  for (i in seq_len(nrow(todo))) {
    if (api_used >= max_api) break
    q_str <- body_query(todo$organisation[i], todo$body[i])
    was_cached <- norm_text(q_str) %in% names(wd_search_cache$nb)
    hits <- wd_search(q_str, "nb")
    if (!was_cached && !offline) api_used <- api_used + 1L
    if (length(hits) > 0) {
      cand_by_row[[i]] <- list(query = q_str, hits = hits)
      all_cands <- c(all_cands, vapply(hits, `[[`, "", "qid"))
    } else if (todo$body_key[i] %in% GENERIC_BODIES) {
      todo[i, `:=`(suggested_status = "no_item", confidence = "medium", method = "generic_body_no_item")]
    }
    if (api_used > 0L && api_used %% 25L == 0L) flush_caches()
  }
  flush_caches()

  if (length(all_cands) > 0) {
    meta <- fetch_entity_meta(all_cands)
    for (i in seq_len(nrow(todo))) {
      rec_i <- cand_by_row[[i]]
      if (is.null(rec_i)) next
      q_norm <- norm_text(rec_i$query)
      pqid <- todo$org_qid[i]
      scored <- lapply(rec_i$hits, function(h) {
        m <- meta[[h$qid]]
        if (is.null(m) || isTRUE(m$missing)) return(NULL)
        if (isTRUE(m$is_human) || isTRUE(m$is_disambig)) return(NULL)
        if (nzchar(pqid) && h$qid == pqid) return(NULL) # don't match body to the parent org itself
        names_all <- unique(c(m$label_nb, m$label_en, h$label, unlist(m$aliases)))
        exact <- q_norm %in% norm_text(names_all)
        linked_parent <- nzchar(pqid) && (pqid %in% unlist(m$parents))
        sc <- 0L
        if (exact) sc <- sc + 35L
        if (linked_parent) sc <- sc + 25L
        if (isTRUE(m$is_org)) sc <- sc + 15L
        if (isTRUE(m$is_norway)) sc <- sc + 10L
        list(qid = h$qid,
             label = if (nzchar(m$label_nb %||% "")) m$label_nb else (m$label_en %||% h$label),
             desc = if (nzchar(m$desc_nb %||% "")) m$desc_nb else (m$desc_en %||% h$description),
             score = sc, exact = exact, linked_parent = linked_parent, is_org = isTRUE(m$is_org))
      })
      scored <- Filter(Negate(is.null), scored)
      if (length(scored) == 0) {
        if (todo$body_key[i] %in% GENERIC_BODIES) {
          todo[i, `:=`(suggested_status = "no_item", confidence = "medium", method = "generic_body_no_item")]
        }
        next
      }
      ord <- order(vapply(scored, `[[`, 0L, "score"), decreasing = TRUE)
      scored <- scored[ord]
      top <- scored[[1]]
      second_sc <- if (length(scored) >= 2) scored[[2]]$score else -999L
      conf <- if (top$exact && (top$linked_parent || top$is_org) && (top$score - second_sc) >= 15L) "high"
              else if (top$score >= 35L) "medium" else "low"
      alts <- paste(vapply(head(scored, 3), function(s) sprintf("%s:%s(%d)", s$qid, s$label, s$score), ""), collapse = " | ")
      todo[i, `:=`(suggested_qid = top$qid, suggested_label = top$label, suggested_desc = top$desc,
                   suggested_status = if (conf == "high") "matched" else "needs_review",
                   confidence = conf, method = "wd_body_search", alt_candidates = alts)]
    }
  }

  out_bodies <- file.path(WD$data_dir, "reconcile_suggestions_bodies.csv")
  fwrite(todo, out_bodies)
  cat(sprintf("  Bodies summary: %d checked | high=%d, medium=%d, low=%d, no_item=%d -> %s\n",
              nrow(todo), todo[confidence == "high", .N], todo[confidence == "medium" & suggested_status != "no_item", .N],
              todo[confidence == "low", .N], todo[suggested_status == "no_item", .N], out_bodies))
  if (do_apply) apply_matches("bodies", c("org_key", "body_key"), todo, apply_no_item = do_apply_noitem)
}

# ============================================================================================
# 3. ROLES
# ============================================================================================
if ("roles" %in% only_tables) {
  cat("=== Reconciling roles ===\n")
  roles <- fread(file.path(WD$mapping_dir, "roles.csv"), encoding = "UTF-8", colClasses = "character", na.strings = NULL)
  roles[, eff := effective_status(roles)]
  ctx_path <- file.path(WD$data_dir, "mapping_context_roles.csv")
  ctx <- if (file.exists(ctx_path)) fread(ctx_path, encoding = "UTF-8", colClasses = "character") else data.table()
  if (!"n_disclosures" %in% names(ctx)) ctx[, n_disclosures := "1"]

  todo <- merge(roles[eff %in% c("unreviewed", "needs_review"), .(role_key, role, current_status = status)],
                ctx[, .(role_key, n_disclosures = as.integer(n_disclosures), sections, example)],
                by = "role_key", all.x = TRUE)
  todo[is.na(n_disclosures), n_disclosures := 0L]
  todo[is.na(sections), sections := ""]
  todo[is.na(example), example := ""]
  todo <- todo[n_disclosures >= min_disc]
  setorder(todo, -n_disclosures, role_key)

  todo[, `:=`(suggested_qid = "", suggested_label = "", suggested_desc = "",
              confidence = "", method = "", alt_candidates = "")]

  # Stage 1: Exact match against P39 role labels already in our local Wikidata snapshot
  st_path <- file.path(WD$data_dir, "wikidata", "statements.csv")
  if (file.exists(st_path)) {
    st <- fread(st_path, encoding = "UTF-8", colClasses = "character")
    p39_roles <- unique(st[property == "P39" & grepl("^Q[0-9]+$", item) & nzchar(item_label),
                           .(role_key = norm_text(item_label), qid = item, label = item_label)])
    p39_uniq <- p39_roles[, .(n_q = uniqueN(qid), qid = qid[1], label = label[1]), by = role_key][n_q == 1L]
    for (i in seq_len(nrow(todo))) {
      m <- p39_uniq[role_key == todo$role_key[i]]
      if (nrow(m) == 1) {
        todo[i, `:=`(suggested_qid = m$qid[1], suggested_label = m$label[1],
                     confidence = "high", method = "wd_snapshot_p39")]
      }
    }
  }
  cat(sprintf("  Stage 1 (local P39 snapshot): %d matched\n", todo[confidence == "high", .N]))

  # Stage 2: Wikidata wbsearchentities (nb on role_key first so broken English labels don't mislead!)
  need_wd <- which(todo$confidence == "")
  cand_by_row <- vector("list", nrow(todo))
  all_cands <- character()
  api_used <- 0L
  for (i in need_wd) {
    if (api_used >= max_api) break
    q_nb <- todo$role_key[i]
    was_cached <- q_nb %in% names(wd_search_cache$nb)
    hits <- wd_search(q_nb, "nb")
    if (!was_cached && !offline) api_used <- api_used + 1L
    # If nb found nothing and role column has an English label (e.g. from prior reconciliation), try en
    if (length(hits) == 0 && nzchar(todo$role[i]) && norm_text(todo$role[i]) != q_nb) {
      hits <- wd_search(todo$role[i], "en")
    }
    if (length(hits) > 0) {
      cand_by_row[[i]] <- hits
      all_cands <- c(all_cands, vapply(hits, `[[`, "", "qid"))
    }
    if (api_used > 0L && api_used %% 25L == 0L) flush_caches()
  }
  flush_caches()

  if (length(all_cands) > 0) {
    meta <- fetch_entity_meta(all_cands)
    for (i in need_wd) {
      hits <- cand_by_row[[i]]
      if (is.null(hits) || length(hits) == 0) next
      rk <- todo$role_key[i]
      scored <- lapply(hits, function(h) {
        m <- meta[[h$qid]]
        if (is.null(m) || isTRUE(m$missing)) return(NULL)
        if (isTRUE(m$is_human) || isTRUE(m$is_disambig)) return(NULL)
        names_nb <- norm_text(c(m$label_nb, h$label, unlist(m$aliases)))
        exact_primary_nb <- nzchar(m$label_nb %||% "") && rk == norm_text(m$label_nb)
        exact_nb <- rk %in% names_nb
        is_meta <- h$qid %in% c("Q4164871", "Q12737077", "Q214339")
        sc <- 0L
        if (exact_primary_nb) sc <- sc + 40L else if (exact_nb) sc <- sc + 30L
        if (isTRUE(m$is_role) && !is_meta) sc <- sc + 30L
        list(qid = h$qid,
             label = if (nzchar(m$label_nb %||% "")) m$label_nb else (m$label_en %||% h$label),
             desc = if (nzchar(m$desc_nb %||% "")) m$desc_nb else (m$desc_en %||% h$description),
             score = sc, exact_primary_nb = exact_primary_nb, exact_nb = exact_nb,
             is_role = isTRUE(m$is_role) && !is_meta)
      })
      scored <- Filter(Negate(is.null), scored)
      if (length(scored) == 0) next
      ord <- order(vapply(scored, `[[`, 0L, "score"), decreasing = TRUE)
      scored <- scored[ord]
      top <- scored[[1]]
      second_sc <- if (length(scored) >= 2) scored[[2]]$score else -999L
      conf <- if (top$exact_primary_nb && top$is_role && (top$score - second_sc) >= 15L) "high"
              else if (top$score >= 30L) "medium" else "low"
      alts <- paste(vapply(head(scored, 3), function(s) sprintf("%s:%s(%d)", s$qid, s$label, s$score), ""), collapse = " | ")
      todo[i, `:=`(suggested_qid = top$qid, suggested_label = top$label, suggested_desc = top$desc,
                   confidence = conf, method = "wd_role_search", alt_candidates = alts)]
    }
  }

  out_roles <- file.path(WD$data_dir, "reconcile_suggestions_roles.csv")
  fwrite(todo, out_roles)
  cat(sprintf("  Roles summary: %d checked | high=%d, medium=%d, low=%d, none=%d -> %s\n",
              nrow(todo), todo[confidence == "high", .N], todo[confidence == "medium", .N],
              todo[confidence == "low", .N], todo[confidence == "", .N], out_roles))
  if (do_apply) apply_matches("roles", "role_key", todo)
}

flush_caches()
if (!do_apply) {
  cat("Dry run complete. Inspect wikidata/data/reconcile_suggestions_*.csv, then rerun with --apply to write high-confidence matches.\n")
}
