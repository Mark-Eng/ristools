# Stand-in providers for ris_enrich() tests. The real ones do one network
# round-trip in their lookup function; these answer from fixed data instead.

# answers every query, DOI or title, with the same candidate (or nothing)
fixed_provider <- function(name, cand) {
  list(name = name, lookup = function(query) {
    if (is.null(cand)) {
      return(NULL)
    }
    if (!is.na(query$doi)) cand else list(cand)
  })
}

# Answers a DOI query with the record keyed by that DOI (lower-cased), and a
# title query with `title_hits`, a list of candidates best first. This split is
# what DOI verification and correction need: a wrong DOI returns the wrong
# paper, while a title search finds the right one. `log`, an environment, if
# given, records every query.
routing_provider <- function(name, by_doi = list(), title_hits = list(),
                             log = NULL) {
  list(name = name, lookup = function(query) {
    if (!is.null(log)) {
      log$queries <- c(log$queries, list(query))
    }
    if (!is.na(query$doi)) {
      return(by_doi[[tolower(query$doi)]])
    }
    title_hits
  })
}

failing_provider <- function(name, msg = "HTTP 503 from https://example.org") {
  list(name = name, lookup = function(query) stop(msg, call. = FALSE))
}

# one-record data frame in read_ris() shape
ris_df <- function(...) {
  data.frame(TY = "JOUR", ..., stringsAsFactors = FALSE)
}

# ris_enrich() quietly: no progress bar, no summary message
enrich_quiet <- function(df, ...) {
  suppressMessages(ris_enrich(df, progress = FALSE, cache = FALSE, ...))
}

# config for calling the built-in lookups directly
test_enrich_cfg <- function() {
  list(email = "", s2_api_key = "", openalex_api_key = "", timeout = 5,
       max_tries = 1L, search_rows = 5L)
}

clear_enrich_cache <- function() {
  rm(list = ls(enrich_cache, all.names = TRUE), envir = enrich_cache)
}
