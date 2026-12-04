# ============================================================================
#  Metadata enrichment
#
#  Ported from sr-platform's app/enrichment/service.py, minus the platform
#  plumbing (sessions, jobs, provenance, paging). Two rules carry over:
#
#   - Fill-only. A field is written only where every tag that can carry it is
#     empty. The first provider, in the order given, to supply a field wins,
#     because once it is filled it is no longer empty for the ones after.
#   - DOI first. A record with both a DOI and a title has its DOI checked
#     before anything is filled, so the gaps are filled from the record the
#     DOI was settled on and never from a DOI that turned out to be wrong.
#
#  Fidelity: enrichment only ever writes empty cells, and new tags go in new
#  columns that are NA for every other record. Since write_ris() skips NA, a
#  record enrichment did not touch writes back byte-identical, and one it did
#  touch differs only in the tags it filled (and DO, with doi_mode = "correct").
#  The audit report rides on an attribute, which write_ris() never reads.
# ============================================================================

# the fields ris_enrich() can fill
enrich_fields <- function() {
  c(
    "authors", "year", "abstract", "doi", "journal", "volume", "issue",
    "pages", "publisher", "url", "language"
  )
}


# Field -> RIS tags. `present`: any of these non-empty means the field is
# present. `write`: tags a fill may go to; the one the data frame already uses
# most is chosen (see enrich_target_tags()), else the first. Lists follow
# ris_tag_lookup(), with two deliberate exclusions from `present`: T3 (a series
# title, not a journal) and DA under `write` (a date, not a year).
enrich_field_tags <- function() {
  list(
    authors = list(present = c("AU", "A1"), write = c("AU", "A1")),
    year = list(present = c("PY", "Y1", "DA"), write = c("PY", "Y1")),
    abstract = list(present = c("AB", "N2"), write = c("AB", "N2")),
    doi = list(present = c("DO", "DI"), write = "DO"),
    journal = list(
      present = c("JO", "JF", "T2", "JA", "JT", "SO"),
      write = c("JO", "JF", "T2", "JA")
    ),
    volume = list(present = "VL", write = "VL"),
    issue = list(present = "IS", write = "IS"),
    pages = list(present = c("SP", "BP", "EP"), write = c("SP", "EP")),
    publisher = list(present = "PB", write = "PB"),
    url = list(present = "UR", write = "UR"),
    language = list(present = "LA", write = "LA")
  )
}


# A field is written to the tag the file already uses for it: an Ovid export
# (A1/Y1/N2/JF) is filled in A1/Y1/N2/JF, an EconLit one in AU/PY/AB/JO, so an
# enriched file does not end up with two author columns. Among the candidate
# tags the data frame has, the most-populated wins (ties: list order); with
# none, the first. Pages always go to SP/EP.
enrich_target_tags <- function(df) {
  spec <- enrich_field_tags()
  out <- lapply(names(spec), function(f) {
    w <- spec[[f]]$write
    if (f == "pages" || length(w) == 1) {
      return(w)
    }
    have <- w[w %in% colnames(df)]
    if (!length(have)) {
      return(w[1])
    }
    filled <- vapply(have, function(tg) sum(!cell_blank(df[[tg]])), numeric(1))
    have[which.max(filled)]
  })
  stats::setNames(out, names(spec))
}


cell_blank <- function(v) {
  if (is.list(v)) {
    return(vapply(v, function(e) {
      length(e) == 0 || all(is.na(e)) || !any(nzchar(trimws(as.character(e))))
    }, logical(1)))
  }
  v <- as.character(v)
  is.na(v) | !nzchar(trimws(v))
}


cell_value <- function(df, i, tag) {
  if (!(tag %in% colnames(df))) {
    return(NA_character_)
  }
  v <- df[[tag]][i]
  if (is.list(v)) {
    v <- unlist(v)[1]
  }
  if (length(v) == 0 || cell_blank(v)) NA_character_ else as.character(v)
}


# first value of the first non-empty tag; multi-value cells are split on the
# delimiter
first_value <- function(df, i, tags) {
  for (tg in tags) {
    v <- cell_value(df, i, tg)
    if (!is.na(v)) {
      parts <- trimws(strsplit(v, ris_sep(), fixed = TRUE)[[1]])
      parts <- parts[nzchar(parts)]
      if (length(parts)) {
        return(parts[1])
      }
    }
  }
  NA_character_
}


field_empty <- function(df, i, field) {
  all(vapply(
    enrich_field_tags()[[field]]$present,
    function(tg) is.na(cell_value(df, i, tg)),
    logical(1)
  ))
}


# What is known about record i before enrichment
enrich_record_info <- function(df, i) {
  doi_tag <- NA_character_
  doi <- NA_character_
  for (tg in c("DO", "DI")) {
    v <- clean_doi(first_value(df, i, tg))
    if (!is.na(v)) {
      doi <- v
      doi_tag <- tg
      break
    }
  }
  authors <- character(0)
  for (tg in c("AU", "A1")) {
    v <- cell_value(df, i, tg)
    if (!is.na(v)) {
      authors <- trimws(strsplit(v, ris_sep(), fixed = TRUE)[[1]])
      authors <- authors[nzchar(authors)]
      break
    }
  }
  year <- NA_integer_
  for (tg in c("PY", "Y1", "DA")) {
    v <- cell_value(df, i, tg)
    if (!is.na(v) && grepl("[0-9]{4}", v)) {
      year <- as.integer(regmatches(v, regexpr("[0-9]{4}", v)))
      break
    }
  }
  list(
    title = first_value(df, i, c("TI", "T1")),
    doi = doi,
    doi_tag = doi_tag,
    authors = authors,
    year = year
  )
}


# A provider value -> what goes in the cell. Whitespace (including the line
# breaks abstracts arrive with) is collapsed, since write_ris() writes one line
# per value, and the multi-value delimiter is replaced: a " | " inside an
# abstract would otherwise be split into two AB lines on write.
clean_fill_value <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x[1])) {
    return(NA_character_)
  }
  x <- trimws(gsub("[[:space:]]+", " ", as.character(x[1])))
  x <- gsub(ris_sep(), " / ", x, fixed = TRUE)
  if (nzchar(x)) x else NA_character_
}


# a fake provider may return a bare candidate, a list of them, or NULL;
# normalise to a list of complete candidates
normalise_hits <- function(v, provider) {
  if (is.null(v) || !length(v)) {
    return(list())
  }
  is_cand <- function(x) {
    is.list(x) && !is.null(names(x)) &&
      any(c("title", "doi", "abstract", "authors") %in% names(x))
  }
  hits <- if (is_cand(v)) list(v) else Filter(is_cand, v)
  lapply(hits, function(h) {
    do.call(
      new_candidate,
      c(list(provider = provider), h[setdiff(names(h), "provider")])
    )
  })
}


# ----------------------------------------------------------------------------
#  The run context: providers, settings, caches, failure tracking and the
#  report rows, in one environment so the helpers below can update it.
# ----------------------------------------------------------------------------

# session cache of DOI-keyed lookups for the built-in providers. Never title
# searches: two different records with similar titles must not share an answer.
enrich_cache <- new.env(parent = emptyenv())
enrich_state <- new.env(parent = emptyenv())

# consecutive failures after which a provider is skipped for the rest of a run,
# so an API that is down or refusing (no key, quota spent) is not retried for
# every remaining record
enrich_max_consecutive_failures <- function() 5L


enrich_add_row <- function(ctx, action, field = NA, tag = NA, value = NA,
                           provider = NA, reason = NA, old_doi = NA,
                           new_doi = NA, record_title = NA) {
  ctx$rows[[length(ctx$rows) + 1L]] <- list(
    record = ctx$i, action = action, field = field, tag = tag,
    value = value, provider = provider, doi_status = NA, old_doi = old_doi,
    new_doi = new_doi, record_title = record_title, reason = reason
  )
  invisible(NULL)
}


enrich_call_lookup <- function(ctx, p, query) {
  if (p$name %in% ctx$disabled) {
    ctx$failures[[p$name]] <- (ctx$failures[[p$name]] %||% 0L) + 1L
    enrich_add_row(
      ctx, "error", provider = p$name,
      reason = "not looked up: provider disabled after repeated failures"
    )
    return(list(ok = FALSE))
  }
  v <- tryCatch(p$lookup(query), error = function(e) e)
  if (inherits(v, "error")) {
    ctx$failures[[p$name]] <- (ctx$failures[[p$name]] %||% 0L) + 1L
    ctx$consecutive[[p$name]] <- (ctx$consecutive[[p$name]] %||% 0L) + 1L
    enrich_add_row(ctx, "error", provider = p$name,
                   reason = conditionMessage(v))
    if (ctx$consecutive[[p$name]] >= enrich_max_consecutive_failures()) {
      ctx$disabled <- c(ctx$disabled, p$name)
      message(
        "ris_enrich(): ", p$name, " failed ",
        enrich_max_consecutive_failures(), " times in a row (last: ",
        conditionMessage(v), "); not using it for the rest of this run."
      )
    }
    return(list(ok = FALSE))
  }
  ctx$consecutive[[p$name]] <- 0L
  list(ok = TRUE, value = v)
}


enrich_lookup_doi <- function(ctx, p, doi) {
  key <- paste(p$name, doi_key(doi), sep = "\r")
  if (exists(key, envir = ctx$memo, inherits = FALSE)) {
    return(list(ok = TRUE, cand = get(key, envir = ctx$memo)))
  }
  use_session <- ctx$cache && p$cacheable
  if (use_session && exists(key, envir = enrich_cache, inherits = FALSE)) {
    cand <- get(key, envir = enrich_cache)
    assign(key, cand, envir = ctx$memo)
    return(list(ok = TRUE, cand = cand))
  }
  r <- enrich_call_lookup(
    ctx, p,
    list(doi = doi, title = NA_character_, authors = character(0),
         year = NA_integer_)
  )
  if (!r$ok) {
    return(r)
  }
  hits <- normalise_hits(r$value, p$name)
  cand <- if (length(hits)) hits[[1]] else NULL
  # a miss is remembered for this run only; a hit for the session
  assign(key, cand, envir = ctx$memo)
  if (use_session && !is.null(cand)) {
    assign(key, cand, envir = enrich_cache)
  }
  list(ok = TRUE, cand = cand)
}


# one title search per provider per record, remembered for that record only
enrich_title_search <- function(ctx, p, rec) {
  if (exists(p$name, envir = ctx$rec_memo, inherits = FALSE)) {
    return(get(p$name, envir = ctx$rec_memo))
  }
  r <- enrich_call_lookup(
    ctx, p,
    list(doi = NA_character_, title = rec$title, authors = rec$authors,
         year = rec$year)
  )
  out <- if (!r$ok) {
    list(ok = FALSE)
  } else {
    hits <- normalise_hits(r$value, p$name)
    hit <- NULL
    for (h in hits) {
      if (accept_title_search(rec$title, h$title, ctx$match)) {
        hit <- h
        break
      }
    }
    reason <- NA_character_
    if (is.null(hit)) {
      reasons <- vapply(
        hits,
        function(h) title_rejection_reason(rec$title, h$title, ctx$match),
        character(1)
      )
      # a guard rejection says more than "does not match"
      guarded <- reasons[!is.na(reasons) &
        !startsWith(reasons, "candidate title does not match")]
      reason <- if (length(guarded)) {
        guarded[1]
      } else if (length(hits)) {
        "no candidate title matched"
      } else {
        "not found"
      }
    }
    list(ok = TRUE, hit = hit, reason = reason)
  }
  assign(p$name, out, envir = ctx$rec_memo)
  out
}


enrich_set_cell <- function(ctx, tag, value) {
  if (!(tag %in% colnames(ctx$df))) {
    ctx$df[[tag]] <- NA_character_
  } else if (!is.character(ctx$df[[tag]])) {
    ctx$df[[tag]] <- as.character(ctx$df[[tag]])
  }
  ctx$df[[tag]][ctx$i] <- value
}


# fill record i's empty requested fields from `cand`; returns how many fields
enrich_apply <- function(ctx, cand, provider) {
  n <- 0L
  for (f in ctx$fields) {
    if (!field_empty(ctx$df, ctx$i, f)) {
      next
    }
    tag <- ctx$targets[[f]]
    if (f == "authors") {
      a <- vapply(cand$authors, clean_fill_value, character(1),
                  USE.NAMES = FALSE)
      a <- a[!is.na(a)]
      value <- if (length(a)) paste(a, collapse = ris_sep()) else NA_character_
    } else if (f == "pages") {
      pg <- clean_fill_value(cand$pages)
      if (is.na(pg)) {
        next
      }
      parts <- pages_to_tags(pg)
      if (!length(parts)) {
        next
      }
      for (k in names(parts)) {
        tg <- if (k == "startpage") "SP" else "EP"
        enrich_set_cell(ctx, tg, parts[[k]])
        enrich_add_row(ctx, "filled", field = f, tag = tg,
                       value = parts[[k]], provider = provider)
      }
      n <- n + 1L
      next
    } else if (f == "doi") {
      value <- clean_doi(cand$doi)
    } else if (f == "year") {
      value <- if (!is.na(cand$year)) as.character(cand$year) else NA_character_
    } else {
      value <- clean_fill_value(cand[[f]])
    }
    if (is.na(value)) {
      next
    }
    enrich_set_cell(ctx, tag, value)
    enrich_add_row(ctx, "filled", field = f, tag = tag, value = value,
                   provider = provider)
    n <- n + 1L
  }
  ext <- cand$external_ids
  if (length(ext)) {
    for (scheme in names(ext)) {
      if (!(scheme %in% ctx$rec_ext)) {
        ctx$rec_ext <- c(ctx$rec_ext, scheme)
        enrich_add_row(ctx, "external_id", field = scheme,
                       value = as.character(ext[[scheme]]), provider = provider)
      }
    }
  }
  n
}


# Verify, or where justified correct, the record's DOI (sr-platform's
# _resolve_doi). For each provider in order: look the DOI up; if its title
# passes DOI verification, the DOI is verified. Otherwise it is suspect, and a
# title search with the same provider may find a *different* DOI whose title
# passes DOI correction. One difference: a DOI record with no title is no
# evidence either way, so it neither verifies nor triggers a correction.
enrich_resolve_doi <- function(ctx, rec) {
  m <- ctx$match
  record_title <- NA_character_
  notice <- FALSE
  failed <- FALSE
  for (p in ctx$providers) {
    r <- enrich_lookup_doi(ctx, p, rec$doi)
    if (!r$ok) {
      failed <- TRUE
      next
    }
    cand <- r$cand
    if (is.null(cand) || is.na(cand$title)) {
      next
    }
    if (accept_doi_verify(rec$title, cand$title, m)) {
      return(list(status = "verified", cand = cand, provider = p$name))
    }
    record_title <- cand$title
    notice <- notice || title_notice_mismatch(rec$title, cand$title, m)
    if (title_n_tokens(rec$title) >= m$min_title_tokens) {
      ts <- enrich_title_search(ctx, p, rec)
      hit <- if (isTRUE(ts$ok)) ts$hit else NULL
      if (
        !is.null(hit) &&
          !is.na(doi_key(hit$doi)) &&
          doi_key(hit$doi) != doi_key(rec$doi) &&
          accept_doi_correction(rec$title, hit$title, m)
      ) {
        return(list(
          status = "corrected", cand = hit, provider = p$name,
          new_doi = clean_doi(hit$doi), record_title = cand$title
        ))
      }
    }
  }
  if (!is.na(record_title)) {
    return(list(
      status = "suspect",
      record_title = record_title,
      reason = if (notice) {
        "the DOI resolves to an erratum/correction/retraction/reply notice"
      } else {
        "the DOI's record has a different title and no confident replacement was found"
      }
    ))
  }
  list(
    status = "unconfirmed",
    reason = if (failed) {
      "DOI lookups failed; see the error rows"
    } else {
      "no provider holds this DOI"
    }
  )
}


enrich_one <- function(ctx) {
  i <- ctx$i
  rec <- enrich_record_info(ctx$df, i)
  ctx$rec_memo <- new.env(parent = emptyenv())
  ctx$rec_ext <- character(0)
  first_row <- length(ctx$rows) + 1L
  m <- ctx$match

  empty_now <- function() {
    ctx$fields[vapply(ctx$fields, function(f) field_empty(ctx$df, i, f),
                      logical(1))]
  }
  had_empty <- length(empty_now()) > 0

  status <- if (is.na(rec$doi)) NA_character_ else "unconfirmed"
  use_doi <- rec$doi
  seed <- NULL
  seed_provider <- NA_character_
  corrected <- FALSE
  would_correct <- FALSE

  if (is.na(rec$title) && is.na(rec$doi)) {
    enrich_add_row(ctx, "skipped", reason = "no title or DOI to look up")
    return(enrich_finish(ctx, first_row, status, FALSE, FALSE))
  }

  if (!is.na(rec$doi) && ctx$doi_mode != "off") {
    if (is.na(rec$title)) {
      enrich_add_row(ctx, "doi_unconfirmed", field = "doi", tag = rec$doi_tag,
                     value = rec$doi,
                     reason = "no title to verify the DOI against")
    } else {
      res <- enrich_resolve_doi(ctx, rec)
      status <- res$status
      if (status == "verified") {
        seed <- res$cand
        seed_provider <- res$provider
        enrich_add_row(ctx, "doi_verified", field = "doi", tag = rec$doi_tag,
                       value = rec$doi, provider = res$provider)
      } else if (status == "corrected" && ctx$doi_mode == "correct") {
        enrich_set_cell(ctx, rec$doi_tag, res$new_doi)
        enrich_add_row(
          ctx, "doi_corrected", field = "doi", tag = rec$doi_tag,
          value = res$new_doi, provider = res$provider,
          old_doi = rec$doi, new_doi = res$new_doi,
          record_title = res$record_title,
          reason = "the DOI's record had a different title; a title search found this one"
        )
        use_doi <- res$new_doi
        seed <- res$cand
        seed_provider <- res$provider
        corrected <- TRUE
      } else if (status == "corrected") {
        # doi_mode = "flag": say what would change, keep the DOI, and fill from
        # the title match rather than from the DOI that failed verification
        status <- "suspect"
        would_correct <- TRUE
        enrich_add_row(
          ctx, "doi_suspect", field = "doi", tag = rec$doi_tag,
          value = rec$doi, provider = res$provider,
          old_doi = rec$doi, new_doi = res$new_doi,
          record_title = res$record_title,
          reason = paste0(
            "the DOI's record has a different title; would be corrected to ",
            res$new_doi, " with doi_mode = \"correct\""
          )
        )
        use_doi <- NA_character_
        seed <- res$cand
        seed_provider <- res$provider
      } else if (status == "suspect") {
        enrich_add_row(ctx, "doi_suspect", field = "doi", tag = rec$doi_tag,
                       value = rec$doi, old_doi = rec$doi,
                       record_title = res$record_title, reason = res$reason)
        use_doi <- NA_character_
      } else {
        enrich_add_row(ctx, "doi_unconfirmed", field = "doi",
                       tag = rec$doi_tag, value = rec$doi, reason = res$reason)
      }
    }
  }

  filled <- 0L
  found <- !is.null(seed)
  if (!is.null(seed)) {
    filled <- filled + enrich_apply(ctx, seed, seed_provider)
  }

  reasons <- character(0)
  for (p in ctx$providers) {
    if (!length(empty_now())) {
      break
    }
    cand <- NULL
    if (!is.na(use_doi)) {
      r <- enrich_lookup_doi(ctx, p, use_doi)
      if (isTRUE(r$ok)) cand <- r$cand
    } else if (!is.na(rec$title)) {
      if (title_n_tokens(rec$title) < m$min_title_tokens) {
        enrich_add_row(ctx, "skipped",
                       reason = "title too short to match on title alone")
        break
      }
      ts <- enrich_title_search(ctx, p, rec)
      if (isTRUE(ts$ok)) {
        cand <- ts$hit
        if (is.null(cand)) {
          reasons <- c(reasons, paste0(p$name, ": ", ts$reason))
        }
      }
    } else {
      break
    }
    if (!is.null(cand)) {
      found <- TRUE
      filled <- filled + enrich_apply(ctx, cand, p$name)
    }
  }

  if (filled == 0L && !corrected) {
    rec_actions <- vapply(
      ctx$rows[seq(first_row, length.out = length(ctx$rows) - first_row + 1L)],
      `[[`, character(1), "action"
    )
    if (!had_empty) {
      if (!length(rec_actions)) {
        enrich_add_row(ctx, "skipped", reason = "no requested field is empty")
      }
    } else if (!found && !("skipped" %in% rec_actions)) {
      enrich_add_row(
        ctx, "no_match",
        reason = if (length(reasons)) {
          paste(reasons, collapse = "; ")
        } else if ("error" %in% rec_actions) {
          "lookups failed; see the error rows"
        } else {
          "not found by any provider"
        }
      )
    } else if (found) {
      enrich_add_row(ctx, "no_match",
                     reason = "matched, but no provider had the empty fields")
    }
  }
  enrich_finish(ctx, first_row, status, filled > 0L || corrected,
                would_correct, filled)
}


# stamp the record's DOI status on each of its report rows
enrich_finish <- function(ctx, first_row, status, changed, would_correct,
                          filled = 0L) {
  n <- length(ctx$rows)
  if (n >= first_row) {
    for (k in first_row:n) {
      ctx$rows[[k]]$doi_status <- status
    }
  }
  list(status = status, changed = changed, would_correct = would_correct,
       filled = filled)
}


enrich_report_frame <- function(rows) {
  cols <- c("record", "action", "field", "tag", "value", "provider",
            "doi_status", "old_doi", "new_doi", "record_title", "reason")
  out <- lapply(cols, function(cl) {
    v <- lapply(rows, function(r) r[[cl]])
    if (cl == "record") {
      as.integer(unlist(v))
    } else {
      vapply(v, function(x) {
        if (is.null(x) || length(x) == 0 || is.na(x)) NA_character_
        else as.character(x)
      }, character(1))
    }
  })
  names(out) <- cols
  if (!length(rows)) {
    out$record <- integer(0)
  }
  data.frame(out, stringsAsFactors = FALSE)
}


enrich_inform_once <- function(key, ...) {
  if (!isTRUE(enrich_state[[key]])) {
    assign(key, TRUE, envir = enrich_state)
    message(...)
  }
}


#' Fill missing metadata from CrossRef, OpenAlex and Semantic Scholar
#'
#' Looks each record up by DOI or title and fills the fields it is missing,
#' abstracts especially, without overwriting anything already there.
#'
#' @param df A data frame of RIS records, as returned by [read_ris()]: columns
#'   named with RIS tags. Records are looked up by DOI (`DO`, else `DI`) and by
#'   title (`TI`, else `T1`).
#' @param providers Which services to ask, in order of precedence: any of
#'   `"crossref"`, `"openalex"` and `"semantic_scholar"`. The first to supply a
#'   field wins. (A list of `list(name =, lookup =)` objects is also accepted,
#'   which is how the tests replace the network; see details.)
#' @param fields Which missing fields to fill: any of `"authors"`, `"year"`,
#'   `"abstract"`, `"doi"`, `"journal"`, `"volume"`, `"issue"`, `"pages"`,
#'   `"publisher"`, `"url"`, `"language"`. Defaults to all of them.
#' @param doi_mode What to do with a DOI the record already has:
#'   * `"correct"` (the default): check it against the title. A DOI that
#'     points at a different paper *and* has a near-identical-title replacement
#'     from a title search is rewritten, with the old value kept in the report.
#'     A mismatched DOI with no confident replacement is kept and flagged. This
#'     is the behaviour of the sr-platform enrichment this function was ported
#'     from.
#'   * `"flag"`: the same checks, but `DO` is never changed; a replacement, if
#'     found, is only reported. Gaps in a flagged record are filled from the
#'     title match, not from the doubtful DOI.
#'   * `"off"`: no checking; the DOI is used as given.
#' @param match Title-matching thresholds, from [match_control()].
#' @param email A contact email for CrossRef's "polite pool", which gets higher
#'   rate limits. Defaults to `getOption("ristools.email")`. Never sent
#'   anywhere else.
#' @param s2_api_key A Semantic Scholar API key, sent as the `x-api-key`
#'   header. Defaults to the `SEMANTIC_SCHOLAR_API_KEY` environment variable.
#' @param openalex_api_key An OpenAlex API key. Defaults to the
#'   `OPENALEX_API_KEY` environment variable. See the cost note below.
#' @param timeout Seconds to wait for each HTTP request.
#' @param cache If `TRUE` (the default), DOI lookups are remembered for the rest
#'   of the R session, so re-running on the same records does not repeat them.
#'   Title searches are never cached.
#' @param progress Show a progress bar. Defaults to `interactive()`.
#'
#' @return `df`, with empty fields filled. New tags (an `AB` column where the
#'   file had none, say) are added as new columns, `NA` for every other record.
#'   The audit report is attached as an attribute; get it with
#'   [enrich_report()].
#'
#' @details
#' ## Fill-only
#' A field is filled only if *every* tag that can carry it is empty, so an
#' abstract in `N2` means the record has an abstract, and a journal in `JF`,
#' `JO`, `T2`, `JA`, `JT` or `SO` means it has a journal. Nothing that is
#' already there is changed, with the single exception of `DO` under
#' `doi_mode = "correct"`. Providers are asked in the order of `providers`,
#' and the first to supply a field wins. A record stops being looked up as soon
#' as none of `fields` is still empty.
#'
#' ## Which tags count, and which are written
#'
#' | field | counts as present | filled into |
#' |---|---|---|
#' | authors | `AU`, `A1` | `AU` or `A1`, one value per author |
#' | year | `PY`, `Y1`, `DA` | `PY` or `Y1` |
#' | abstract | `AB`, `N2` | `AB` or `N2` |
#' | doi | `DO`, `DI` | `DO` |
#' | journal | `JO`, `JF`, `T2`, `JA`, `JT`, `SO` | `JO`, `JF`, `T2` or `JA` |
#' | volume, issue | `VL`, `IS` | `VL`, `IS` |
#' | pages | `SP`, `BP`, `EP` | `SP` and `EP` (`"10-20"` is split) |
#' | publisher, url, language | `PB`, `UR`, `LA` | `PB`, `UR`, `LA` |
#'
#' Where there is a choice, a field is filled into the tag the data frame
#' already uses most for it, so an Ovid export (`A1`, `Y1`, `N2`, `JF`) is
#' filled in those tags and an EconLit export in `AU`, `PY`, `AB`, `JO`, rather
#' than gaining a second column for the same thing. With no such column the
#' first tag listed is used. The title (`TI`/`T1`) is only ever used for lookup.
#'
#' Because only empty cells are written and `write_ris()` skips `NA`, a record
#' enrichment did not touch writes back byte-for-byte as before, and one it did
#' touch differs only in the tags it filled.
#'
#' External identifiers the providers return (PMID, PMCID, arXiv, OpenAlex
#' and Semantic Scholar IDs, ISBN) are listed in the report but not written:
#' RIS has no standard tag for them.
#'
#' ## DOIs are checked before anything is filled
#' For a record with both a DOI and a title (and `doi_mode` not `"off"`), each
#' provider in turn is asked for the DOI. If the record it returns has a
#' matching title, the DOI is **verified** and that record fills the gaps. If
#' not, the DOI is suspect, and the same provider is searched by title: a hit
#' with a *different* DOI and a near-identical title is a **correction**. If
#' no provider verifies or corrects the DOI but one returned a differently
#' titled record, the DOI is **suspect**: it is kept, flagged, and the record
#' is filled from a title search instead. Otherwise (no provider holds the DOI)
#' it is **unconfirmed** and used as given. [match_control()] sets the bars.
#'
#' ## Author names
#' CrossRef returns family and given names separately, so authors come out as
#' `"Family, Given"`. OpenAlex and Semantic Scholar return only a display name,
#' `"Massimo Aria"`, which is inverted with the same heuristic as
#' [apply_ris_tags()]: the last word is the family name, together with any
#' lower-case particles before it (`"van der Berg, Ludo"`) and a trailing
#' `Jr`/`Sr`/`II`/`III`/`IV`. It is a guess, and wrong for names stored
#' family-name first, such as many Chinese and Korean names.
#'
#' ## Failures are not "not found"
#' A provider that answers 404 or returns nothing has not found the record. Any
#' other failure (a timeout, HTTP 429 or 5xx after retries, a refused key) is
#' counted, listed as an `error` row in the report, and summarised in a
#' warning, so an outage is not mistaken for records no one has heard of. A
#' provider that fails five times in a row is not used for the rest of the run.
#'
#' ## Rate limits, keys and cost
#' Requests are throttled per provider and retried with backoff on HTTP 429
#' and 5xx. CrossRef is free; an `email` moves you to its polite pool (3 rather
#' than 1 search per second). Semantic Scholar is free; without a key you share
#' one rate-limited pool with every other anonymous user and should expect
#' failures on large runs. **OpenAlex has required an API key since February
#' 2026**: without one only a small daily allowance is available, and usage
#' beyond a free key's daily allowance is billed to the key's owner. Each record
#' costs up to two requests per provider (a DOI lookup and a title search), so
#' check your OpenAlex usage before enriching a large file.
#'
#' ## Testing without the network
#' Each provider is a `lookup` function taking one query, `list(doi, title,
#' authors, year)`, and doing one network round-trip. For a DOI query it
#' returns one candidate record or `NULL`; for a title query, a list of
#' candidates, best first. A candidate is a named list with any of `title`,
#' `doi`, `authors`, `year`, `abstract`, `journal`, `volume`, `issue`, `pages`,
#' `publisher`, `url`, `language` and `external_ids`. Passing
#' `providers = list(list(name = "fake", lookup = my_function))` runs
#' everything else unchanged.
#'
#' @examples
#' \dontrun{
#' options(ristools.email = "you@example.org")
#' refs <- read_ris("search.ris")
#' refs <- ris_enrich(refs)
#' enrich_report(refs)
#' write_ris(refs, "search_enriched.ris")
#' }
#'
#' # offline, with a stand-in provider
#' df <- data.frame(
#'   TY = "JOUR",
#'   TI = "Cash transfers and child health in Kenya",
#'   stringsAsFactors = FALSE
#' )
#' fake <- list(
#'   name = "fake",
#'   lookup = function(query) list(list(
#'     title = "Cash transfers and child health in Kenya",
#'     abstract = "An abstract.",
#'     year = 2021
#'   ))
#' )
#' out <- ris_enrich(df, providers = list(fake), progress = FALSE)
#' out$AB
#' enrich_report(out)
#'
#' @seealso [match_control()] for the title-matching thresholds,
#'   [enrich_report()] for the audit trail.
#'
#' @export
ris_enrich <- function(
  df,
  providers = c("crossref", "openalex", "semantic_scholar"),
  fields = enrich_fields(),
  doi_mode = c("correct", "flag", "off"),
  match = match_control(),
  email = getOption("ristools.email"),
  s2_api_key = Sys.getenv("SEMANTIC_SCHOLAR_API_KEY", ""),
  openalex_api_key = Sys.getenv("OPENALEX_API_KEY", ""),
  timeout = 10,
  cache = TRUE,
  progress = interactive()
) {
  if (inherits(df, "ris_records")) {
    stop(
      "ris_enrich() takes a data frame; convert with ris_to_df() first",
      call. = FALSE
    )
  }
  if (!inherits(df, "data.frame")) {
    stop("ris_enrich() takes a data frame of RIS records", call. = FALSE)
  }
  if (!any(c("TI", "T1", "DO", "DI") %in% colnames(df))) {
    stop(
      "ris_enrich() looks records up by title (TI or T1) or DOI (DO or DI), ",
      "and df has none of those columns. It needs the RIS-tag columns ",
      "read_ris() produces; a BibTeX read has field names instead.",
      call. = FALSE
    )
  }
  if (!is.character(fields) || !length(fields)) {
    stop("fields must be a character vector", call. = FALSE)
  }
  bad <- setdiff(fields, enrich_fields())
  if (length(bad)) {
    stop(
      "unknown field(s): ", paste(bad, collapse = ", "), ". Use any of ",
      paste(enrich_fields(), collapse = ", "), ".",
      call. = FALSE
    )
  }
  doi_mode <- match.arg(doi_mode)
  if (!inherits(match, "ristools_match_control")) {
    if (is.list(match)) {
      match <- do.call(match_control, match)
    } else {
      stop("match must come from match_control()", call. = FALSE)
    }
  }
  if (is.null(email) || (length(email) == 1 && is.na(email))) {
    email <- ""
  }
  if (!is.character(email) || length(email) != 1) {
    stop("email must be a single string", call. = FALSE)
  }
  s2_api_key <- if (is.null(s2_api_key) || is.na(s2_api_key)) "" else s2_api_key
  openalex_api_key <- if (is.null(openalex_api_key) || is.na(openalex_api_key)) {
    ""
  } else {
    openalex_api_key
  }

  cfg <- list(
    email = email,
    s2_api_key = s2_api_key,
    openalex_api_key = openalex_api_key,
    timeout = timeout,
    max_tries = 4L,
    search_rows = 5L
  )
  provs <- build_enrich_providers(providers, cfg)
  builtin <- vapply(provs, function(p) p$cacheable, logical(1))
  pnames <- vapply(provs, `[[`, character(1), "name")
  if (any(builtin & pnames == "crossref") && !nzchar(email)) {
    enrich_inform_once(
      "email",
      "ris_enrich(): no contact email set, so CrossRef requests use its ",
      "public pool (lower rate limits). Set options(ristools.email = ",
      "\"you@example.org\") or pass email =."
    )
  }
  if (any(builtin & pnames == "openalex") && !nzchar(openalex_api_key)) {
    enrich_inform_once(
      "openalex_key",
      "ris_enrich(): no OpenAlex API key (OPENALEX_API_KEY). OpenAlex allows ",
      "only a small daily allowance without one; requests past it fail and ",
      "are reported. A free key is available at https://openalex.org/settings/api."
    )
  }

  ctx <- new.env(parent = emptyenv())
  ctx$df <- df
  ctx$providers <- provs
  ctx$fields <- fields
  ctx$doi_mode <- doi_mode
  ctx$match <- match
  ctx$cache <- isTRUE(cache)
  ctx$memo <- new.env(parent = emptyenv())
  ctx$targets <- enrich_target_tags(df)
  ctx$rows <- list()
  ctx$failures <- list()
  ctx$consecutive <- list()
  ctx$disabled <- character(0)

  n <- nrow(df)
  bar <- NULL
  if (isTRUE(progress) && n > 0) {
    bar <- utils::txtProgressBar(min = 0, max = n, style = 3, file = stderr())
    on.exit(close(bar), add = TRUE)
  }
  tally <- list(changed = 0L, fields = 0L, verified = 0L, corrected = 0L,
                suspect = 0L, would_correct = 0L)
  for (i in seq_len(n)) {
    ctx$i <- i
    out <- enrich_one(ctx)
    tally$changed <- tally$changed + out$changed
    tally$fields <- tally$fields + out$filled
    if (!is.na(out$status)) {
      if (out$status == "verified") tally$verified <- tally$verified + 1L
      if (out$status == "corrected") tally$corrected <- tally$corrected + 1L
      if (out$status == "suspect") tally$suspect <- tally$suspect + 1L
    }
    tally$would_correct <- tally$would_correct + out$would_correct
    if (!is.null(bar)) utils::setTxtProgressBar(bar, i)
  }

  result <- ctx$df
  attr(result, "enrich_report") <- enrich_report_frame(ctx$rows)

  doi_part <- if (doi_mode == "off") {
    ""
  } else {
    paste0(
      "; DOIs: ", tally$verified, " verified, ", tally$corrected,
      " corrected, ", tally$suspect, " suspect",
      if (tally$would_correct) {
        paste0(" (", tally$would_correct, " with a replacement found)")
      }
    )
  }
  message(
    "ris_enrich(): ", n, " records, ", tally$fields, " fields filled in ",
    tally$changed, " records", doi_part, ". See enrich_report()."
  )
  if (length(ctx$failures)) {
    fails <- unlist(ctx$failures)
    warning(
      sum(fails), " lookup(s) failed (",
      paste0(names(fails), ": ", fails, collapse = ", "),
      "). These are failures, not records that were not found: re-run the ",
      "affected records later, or see the 'error' rows of enrich_report().",
      call. = FALSE
    )
  }
  result
}


#' The audit report from [ris_enrich()]
#'
#' Every change [ris_enrich()] made, and every record it skipped or could not
#' match, with the reason.
#'
#' @param df A data frame returned by [ris_enrich()].
#'
#' @return A data frame with one row per change or skip:
#'   * `record`: row number in `df`
#'   * `action`: `"filled"`, `"doi_verified"`, `"doi_corrected"`,
#'     `"doi_suspect"`, `"doi_unconfirmed"`, `"external_id"`, `"skipped"`,
#'     `"no_match"` or `"error"`
#'   * `field`, `tag`, `value`: what was written where (for `external_id`,
#'     `field` is the identifier scheme)
#'   * `provider`: which service it came from, or which failed
#'   * `doi_status`: the record's DOI verdict (`"verified"`, `"corrected"`,
#'     `"suspect"`, `"unconfirmed"`), `NA` for a record with no DOI
#'   * `old_doi`, `new_doi`, `record_title`: for a corrected or suspect DOI,
#'     the DOI before and after (or the replacement found, under
#'     `doi_mode = "flag"`) and the title of the record the old DOI points to
#'   * `reason`: why, for skips, failures, suspect DOIs and no-matches
#'
#' @details
#' The report is stored as an attribute of the data frame, which
#' [write_ris()] ignores, so it never reaches a file. Subsetting the data frame
#' with `[` drops it, so take a copy first if you need it.
#'
#' @examples
#' df <- data.frame(TY = "JOUR", TI = "Malaria", stringsAsFactors = FALSE)
#' none <- list(name = "fake", lookup = function(query) NULL)
#' out <- ris_enrich(df, providers = list(none), progress = FALSE)
#' enrich_report(out)
#'
#' @export
enrich_report <- function(df) {
  rep <- attr(df, "enrich_report", exact = TRUE)
  if (is.null(rep)) {
    stop(
      "no enrichment report found: df did not come from ris_enrich(), or ",
      "was subsetted afterwards (which drops the report)",
      call. = FALSE
    )
  }
  rep
}
