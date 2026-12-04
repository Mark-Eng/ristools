# ============================================================================
#  ris_enrich()
#
#  The network lives behind each provider's lookup function, which these tests
#  replace (see helper-enrich.R), so the merge rules, DOI resolution and the
#  report run without a network. The first block ports sr-platform's
#  test_enrichment.py; then the subset guard end to end; then what is new here.
# ============================================================================

# ------------------------------------------------- ported from sr-platform --

test_that("missing fields are filled", {
  df <- ris_df(TI = "Cash transfers and schooling")
  cand <- list(
    title = "Cash transfers and schooling",
    doi = "10.1000/abc",
    authors = c("Sempé, Lucas"),
    year = 2022L,
    abstract = "A study of within-school inequality.",
    journal = "Journal of Reviews",
    external_ids = c(openalex = "W123")
  )
  out <- enrich_quiet(df, providers = list(fixed_provider("crossref", cand)))

  expect_equal(out$DO, "10.1000/abc")
  expect_equal(out$PY, "2022")
  expect_equal(out$AB, "A study of within-school inequality.")
  expect_equal(out$AU, "Sempé, Lucas")
  expect_equal(out$JO, "Journal of Reviews")

  rep <- enrich_report(out)
  filled <- rep[rep$action == "filled", ]
  expect_setequal(filled$field, c("doi", "year", "abstract", "authors", "journal"))
  expect_true(all(filled$provider == "crossref"))
  # external IDs are reported, never written
  ext <- rep[rep$action == "external_id", ]
  expect_equal(ext$field, "openalex")
  expect_equal(ext$value, "W123")
  expect_false(any(c("openalex", "W123") %in% colnames(out)))
})

test_that("fill-only does not overwrite", {
  df <- ris_df(
    TI = "Already has an abstract",
    AB = "The reviewer's own abstract.",
    PY = "1999"
  )
  cand <- list(
    title = "Already has an abstract",
    doi = "10.1000/new",
    abstract = "A different abstract from the provider.",
    year = 2050L
  )
  out <- enrich_quiet(df, providers = list(fixed_provider("crossref", cand)))

  expect_equal(out$DO, "10.1000/new")
  expect_equal(out$AB, "The reviewer's own abstract.")
  expect_equal(out$PY, "1999")
})

test_that("the first provider to supply a field wins", {
  df <- ris_df(TI = "Two providers disagree")
  first <- list(title = "Two providers disagree", doi = "10.1000/first")
  second <- list(
    title = "Two providers disagree",
    doi = "10.1000/second",
    abstract = "Only from OpenAlex."
  )
  out <- enrich_quiet(df, providers = list(
    fixed_provider("crossref", first),
    fixed_provider("openalex", second)
  ))

  expect_equal(out$DO, "10.1000/first")
  # the second provider still filled the gap the first left
  expect_equal(out$AB, "Only from OpenAlex.")
  rep <- enrich_report(out)
  expect_equal(rep$provider[rep$field == "doi"], "crossref")
  expect_equal(rep$provider[rep$field == "abstract"], "openalex")
})

test_that("no match leaves the record unchanged and says so", {
  df <- ris_df(TI = "Nothing matches this")
  out <- enrich_quiet(df, providers = list(fixed_provider("crossref", NULL)))

  expect_identical(unclass(out)[names(df)], unclass(df)[names(df)])
  expect_identical(colnames(out), colnames(df))
  rep <- enrich_report(out)
  expect_equal(rep$action, "no_match")
  expect_match(rep$reason, "crossref: not found")
})

test_that("a wrong DOI is corrected, then the record fills from it", {
  df <- ris_df(TI = "Cash transfers and schooling", DO = "10.1/wrong")
  wrong <- list(doi = "10.1/wrong", title = "A study of deep-sea fish")
  right <- list(
    doi = "10.1/right",
    title = "Cash transfers and schooling",
    abstract = "A study of within-school inequality.",
    year = 2022L
  )
  p <- routing_provider("crossref", list(`10.1/wrong` = wrong),
                        title_hits = list(right))
  out <- enrich_quiet(df, providers = list(p), doi_mode = "correct")

  expect_equal(out$DO, "10.1/right")
  # gaps come from the corrected record, not the wrong DOI's paper
  expect_equal(out$AB, "A study of within-school inequality.")
  expect_equal(out$PY, "2022")

  rep <- enrich_report(out)
  fix <- rep[rep$action == "doi_corrected", ]
  expect_equal(nrow(fix), 1)
  expect_equal(fix$old_doi, "10.1/wrong")
  expect_equal(fix$new_doi, "10.1/right")
  expect_equal(fix$record_title, "A study of deep-sea fish")
  expect_true(all(rep$doi_status == "corrected"))
})

test_that("a right DOI is kept and the gaps are filled from it", {
  df <- ris_df(TI = "Cash transfers and schooling", DO = "10.1/ok")
  rec <- list(
    doi = "10.1/ok",
    title = "Cash transfers and schooling",
    abstract = "From the verified DOI record."
  )
  p <- routing_provider("crossref", list(`10.1/ok` = rec), title_hits = list())
  out <- enrich_quiet(df, providers = list(p), doi_mode = "correct")

  expect_equal(out$DO, "10.1/ok")
  expect_equal(out$AB, "From the verified DOI record.")
  rep <- enrich_report(out)
  expect_true("doi_verified" %in% rep$action)
  expect_false("doi_corrected" %in% rep$action)
  expect_true(all(rep$doi_status == "verified"))
})

test_that("a suspect DOI with no confident replacement is kept, flagged, and filled from the title", {
  df <- ris_df(TI = "Cash transfers and child health in Kenya", DO = "10.1/suspect")
  wrong <- list(doi = "10.1/suspect", title = "A study of deep-sea fish",
                abstract = "About fish.")
  # the title search finds the paper, but with no DOI to correct to
  by_title <- list(title = "Cash transfers and child health in Kenya",
                   abstract = "About cash transfers.")
  p <- routing_provider("crossref", list(`10.1/suspect` = wrong),
                        title_hits = list(by_title))
  out <- enrich_quiet(df, providers = list(p), doi_mode = "correct")

  expect_equal(out$DO, "10.1/suspect")
  # filled from the title match, never from the doubtful DOI's record
  expect_equal(out$AB, "About cash transfers.")
  rep <- enrich_report(out)
  flag <- rep[rep$action == "doi_suspect", ]
  expect_equal(flag$old_doi, "10.1/suspect")
  expect_equal(flag$record_title, "A study of deep-sea fish")
  expect_true(all(rep$doi_status == "suspect"))
})

# ------------------------------------------------------ the subset guard --

test_that("a one-word title with no DOI is not filled from a title search", {
  df <- ris_df(TI = "Malaria")
  log <- new.env()
  hit <- list(
    title = "Malaria control in sub-Saharan Africa: a review of bed net distribution campaigns",
    abstract = "Someone else's abstract."
  )
  p <- routing_provider("crossref", title_hits = list(hit), log = log)
  out <- enrich_quiet(df, providers = list(p))

  expect_false("AB" %in% colnames(out))
  expect_length(log$queries, 0) # not even asked
  rep <- enrich_report(out)
  expect_equal(rep$action, "skipped")
  expect_match(rep$reason, "too short")
})

test_that("an erratum hit is passed over for the real paper behind it", {
  title <- "Cash transfers and child health in Kenya"
  df <- ris_df(TI = title)
  erratum <- list(title = paste("Erratum:", title), doi = "10.1/erratum",
                  abstract = "Corrects a figure.")
  real <- list(title = title, doi = "10.1/real", abstract = "The real abstract.")
  p <- routing_provider("crossref", title_hits = list(erratum, real))
  out <- enrich_quiet(df, providers = list(p))

  expect_equal(out$DO, "10.1/real")
  expect_equal(out$AB, "The real abstract.")
})

test_that("an erratum alone is reported as the reason for no match", {
  title <- "Cash transfers and child health in Kenya"
  df <- ris_df(TI = title)
  erratum <- list(title = paste("Erratum:", title), abstract = "Corrects a figure.")
  p <- routing_provider("crossref", title_hits = list(erratum))
  out <- enrich_quiet(df, providers = list(p))

  expect_false("AB" %in% colnames(out))
  rep <- enrich_report(out)
  expect_equal(rep$action, "no_match")
  expect_match(rep$reason, "erratum")
})

test_that("a DOI that resolves to an erratum of the title is suspect, not verified", {
  title <- "Cash transfers and child health in Kenya"
  df <- ris_df(TI = title, DO = "10.1/erratum")
  erratum <- list(title = paste("Erratum:", title), doi = "10.1/erratum",
                  abstract = "Corrects a figure.")
  p <- routing_provider("crossref", list(`10.1/erratum` = erratum))
  out <- enrich_quiet(df, providers = list(p), doi_mode = "correct")

  expect_equal(out$DO, "10.1/erratum")
  expect_false("AB" %in% colnames(out)) # not filled from the erratum
  rep <- enrich_report(out)
  flag <- rep[rep$action == "doi_suspect", ]
  expect_equal(nrow(flag), 1)
  expect_match(flag$reason, "erratum")
  expect_true(all(rep$doi_status == "suspect"))
})

test_that("a correction candidate with a longer, superset title is not applied", {
  df <- ris_df(TI = "Teacher incentives and student learning", DO = "10.1/wrong")
  wrong <- list(doi = "10.1/wrong", title = "Deep learning for protein folding")
  superset <- list(
    doi = "10.1/other",
    title = "Teacher incentives and student learning in India",
    abstract = "About India."
  )
  p <- routing_provider("crossref", list(`10.1/wrong` = wrong),
                        title_hits = list(superset))
  out <- enrich_quiet(df, providers = list(p), doi_mode = "correct")

  # token_set 1.0 but token_sort 0.90: good enough to fill from, not to
  # rewrite a DOI
  expect_equal(out$DO, "10.1/wrong")
  rep <- enrich_report(out)
  expect_false("doi_corrected" %in% rep$action)
  expect_true(all(rep$doi_status == "suspect"))
})

# ------------------------------------------------------------- new here --

test_that("an abstract in N2 counts as present", {
  df <- ris_df(T1 = "Cash transfers and schooling", N2 = "Ovid abstract.")
  cand <- list(title = "Cash transfers and schooling", abstract = "Another.")
  out <- enrich_quiet(df, providers = list(fixed_provider("crossref", cand)),
                      fields = "abstract")

  expect_false("AB" %in% colnames(out))
  expect_equal(out$N2, "Ovid abstract.")
  expect_equal(enrich_report(out)$reason, "no requested field is empty")
})

test_that("fills go to the tags the file already uses", {
  df <- data.frame(
    TY = c("JOUR", "JOUR"),
    T1 = c("Cash transfers and schooling", "Another title here"),
    A1 = c(NA, "Smith, J"),
    N2 = c(NA, "An abstract."),
    JF = c(NA, "Journal of Things"),
    Y1 = c(NA, "2020//"),
    stringsAsFactors = FALSE
  )
  cand <- list(title = "Cash transfers and schooling", authors = "Doe, Jane",
               abstract = "Filled.", journal = "J", year = 2021L)
  p <- list(name = "fake", lookup = function(query) {
    if (identical(query$title, "Cash transfers and schooling")) list(cand)
  })
  out <- enrich_quiet(df, providers = list(p))

  expect_equal(out$A1[1], "Doe, Jane")
  expect_equal(out$N2[1], "Filled.")
  expect_equal(out$JF[1], "J")
  expect_equal(out$Y1[1], "2021")
  expect_false(any(c("AU", "AB", "JO", "PY") %in% colnames(out)))
})

test_that("doi_mode = 'flag' never rewrites DO, and says what it would do", {
  df <- ris_df(TI = "Cash transfers and schooling", DO = "10.1/wrong")
  wrong <- list(doi = "10.1/wrong", title = "A study of deep-sea fish",
                abstract = "About fish.")
  right <- list(doi = "10.1/right", title = "Cash transfers and schooling",
                abstract = "About cash.")
  p <- routing_provider("crossref", list(`10.1/wrong` = wrong),
                        title_hits = list(right))
  out <- enrich_quiet(df, providers = list(p), doi_mode = "flag")

  expect_equal(out$DO, "10.1/wrong")
  # filled from the title match, not the doubtful DOI
  expect_equal(out$AB, "About cash.")
  rep <- enrich_report(out)
  flag <- rep[rep$action == "doi_suspect", ]
  expect_equal(flag$new_doi, "10.1/right")
  expect_match(flag$reason, "would be corrected")
  expect_true(all(rep$doi_status == "suspect"))
})

test_that("doi_mode defaults to 'correct'", {
  df <- ris_df(TI = "Cash transfers and schooling", DO = "10.1/wrong")
  wrong <- list(doi = "10.1/wrong", title = "A study of deep-sea fish")
  right <- list(doi = "10.1/right", title = "Cash transfers and schooling")
  p <- routing_provider("crossref", list(`10.1/wrong` = wrong),
                        title_hits = list(right))
  out <- enrich_quiet(df, providers = list(p))
  expect_equal(out$DO, "10.1/right")
  expect_true("doi_corrected" %in% enrich_report(out)$action)
})

test_that("doi_mode = 'off' uses the DOI without checking it", {
  df <- ris_df(TI = "Cash transfers and schooling", DO = "10.1/wrong")
  wrong <- list(doi = "10.1/wrong", title = "A study of deep-sea fish",
                abstract = "About fish.")
  p <- routing_provider("crossref", list(`10.1/wrong` = wrong))
  out <- enrich_quiet(df, providers = list(p), doi_mode = "off")
  expect_equal(out$AB, "About fish.")
  expect_false(any(grepl("^doi_", enrich_report(out)$action)))
})

test_that("HTTP failures are reported, not treated as no match", {
  df <- ris_df(TI = "Cash transfers and schooling")
  expect_warning(
    out <- enrich_quiet(df, providers = list(failing_provider("crossref"))),
    "1 lookup\\(s\\) failed \\(crossref: 1\\)"
  )
  rep <- enrich_report(out)
  expect_true("error" %in% rep$action)
  expect_match(rep$reason[rep$action == "error"], "HTTP 503")
  # the no-match row must not claim the record was not found
  expect_false(any(grepl("not found", rep$reason)))
})

test_that("a failing provider does not stop the next one", {
  df <- ris_df(TI = "Cash transfers and schooling")
  cand <- list(title = "Cash transfers and schooling", abstract = "Got it.")
  expect_warning(
    out <- enrich_quiet(df, providers = list(
      failing_provider("crossref"), fixed_provider("openalex", cand)
    )),
    "failed"
  )
  expect_equal(out$AB, "Got it.")
})

test_that("a provider failing repeatedly is dropped for the rest of the run", {
  df <- data.frame(TY = "JOUR", TI = paste("Some long enough title", 1:8),
                   stringsAsFactors = FALSE)
  calls <- 0
  p <- list(name = "down", lookup = function(query) {
    calls <<- calls + 1
    stop("HTTP 409")
  })
  expect_warning(
    out <- suppressMessages(ris_enrich(df, providers = list(p),
                                       progress = FALSE)),
    "8 lookup"
  )
  expect_equal(calls, enrich_max_consecutive_failures())
  expect_true(any(grepl("disabled", enrich_report(out)$reason)))
})

test_that("providers stop being asked once nothing requested is empty", {
  df <- ris_df(TI = "Cash transfers and schooling")
  cand <- list(title = "Cash transfers and schooling", abstract = "Done.")
  log <- new.env()
  out <- enrich_quiet(df, fields = "abstract", providers = list(
    fixed_provider("crossref", cand),
    routing_provider("openalex", log = log)
  ))
  expect_equal(out$AB, "Done.")
  expect_length(log$queries, 0)
})

test_that("pages are split into SP and EP", {
  df <- ris_df(TI = "Cash transfers and schooling")
  cand <- list(title = "Cash transfers and schooling", pages = "419-41")
  out <- enrich_quiet(df, providers = list(fixed_provider("crossref", cand)))
  expect_equal(out$SP, "419")
  expect_equal(out$EP, "41")
})

test_that("a delimiter inside a filled value cannot split it on write", {
  df <- ris_df(TI = "Cash transfers and schooling")
  cand <- list(title = "Cash transfers and schooling",
               abstract = "Before | after.\nSecond line.")
  out <- enrich_quiet(df, providers = list(fixed_provider("crossref", cand)))
  expect_equal(out$AB, "Before / after. Second line.")
})

test_that("records with neither title nor DOI are skipped", {
  df <- data.frame(TY = "JOUR", TI = NA_character_, AU = "Smith, J",
                   stringsAsFactors = FALSE)
  out <- enrich_quiet(df, providers = list(fixed_provider("crossref", NULL)))
  expect_match(enrich_report(out)$reason, "no title or DOI")
})

test_that("DOI lookups are cached for the session, title searches are not", {
  clear_enrich_cache()
  on.exit(clear_enrich_cache(), add = TRUE)
  n_doi <- 0
  n_title <- 0
  local_mocked_bindings(crossref_lookup = function(query, cfg) {
    if (!is.na(query$doi)) {
      n_doi <<- n_doi + 1
      return(new_candidate("crossref", doi = query$doi,
                           title = "Cash transfers and schooling",
                           abstract = "Cached."))
    }
    n_title <<- n_title + 1
    list()
  })
  df <- data.frame(
    TY = "JOUR",
    TI = c("Cash transfers and schooling", "Something else entirely here"),
    DO = c("10.1/a", NA),
    stringsAsFactors = FALSE
  )
  run <- function() {
    suppressMessages(ris_enrich(df, providers = "crossref", progress = FALSE))
  }
  run()
  run()
  expect_equal(n_doi, 1)
  expect_equal(n_title, 2)
})

test_that("the round trip is exact for untouched records and minimal for touched ones", {
  lines <- c(
    awkward_ris(),
    wrapped_kw_ris(),
    "TY  - JOUR",
    "T1  - Thin record about cash transfers",
    "A1  - Brown, Alice",
    "Y1  - 2019//",
    "M1  - an unusual tag",
    "C7  - e1234",
    "DB  - Some database",
    "ER  - ",
    ""
  )
  f <- write_temp_ris(lines)
  f_plain <- tempfile(fileext = ".ris")
  f_enriched <- tempfile(fileext = ".ris")
  on.exit(unlink(c(f, f_plain, f_enriched)), add = TRUE)

  df <- read_ris(f)
  cand <- list(
    title = "Thin record about cash transfers",
    abstract = "Now with an abstract.",
    journal = "Journal of Enrichment",
    volume = "7",
    pages = "10-20",
    year = 2019L,
    authors = c("Brown, Alice", "Green, Bob")
  )
  p <- list(name = "fake", lookup = function(query) {
    if (identical(query$title, "Thin record about cash transfers")) list(cand)
  })
  out <- enrich_quiet(df, providers = list(p))

  write_ris(df, f_plain)
  write_ris(out, f_enriched)
  plain <- readLines(f_plain)
  enriched <- readLines(f_enriched)

  split_records <- function(x) {
    x <- x[nzchar(x)]
    unname(split(x, cumsum(c(0, head(x == "ER  -", -1)))))
  }
  rp <- split_records(plain)
  re <- split_records(enriched)
  expect_length(re, 3)

  # records 1 and 2 had nothing missing that the fake supplies (or no match),
  # and must be byte-identical
  expect_identical(re[[1]], rp[[1]])
  expect_identical(re[[2]], rp[[2]])

  # record 3 differs only by the tags filled, each one that the report lists.
  # The frame has one N2 abstract (Ovid record) and one AB (EBSCO record); on
  # that tie the first of AB/N2 is used.
  rep <- enrich_report(out)
  filled_tags <- unique(rep$tag[rep$action == "filled"])
  expect_setequal(filled_tags, c("AB", "JF", "VL", "SP", "EP"))
  new_lines <- setdiff(re[[3]], rp[[3]])
  expect_true(all(substr(new_lines, 1, 2) %in% filled_tags))
  expect_identical(re[[3]][!substr(re[[3]], 1, 2) %in% filled_tags], rp[[3]])
  expect_true("AB  - Now with an abstract." %in% re[[3]])
  expect_true("SP  - 10" %in% re[[3]])

  # and the file reads back with the filled values in place
  back <- read_ris(f_enriched)
  expect_equal(back$AB[3], "Now with an abstract.")
  expect_equal(back$M1[3], "an unusual tag")
})

test_that("the report survives write_ris() without reaching the file", {
  df <- ris_df(TI = "Cash transfers and schooling")
  cand <- list(title = "Cash transfers and schooling", abstract = "Done.")
  out <- enrich_quiet(df, providers = list(fixed_provider("crossref", cand)))
  f <- tempfile(fileext = ".ris")
  on.exit(unlink(f))
  expect_silent(write_ris(out, f))
  expect_false(any(grepl("filled|crossref", readLines(f))))
})

test_that("bad input is refused with a pointer to the fix", {
  recs <- df_to_ris(ris_df(TI = "x"))
  expect_error(ris_enrich(recs), "ris_to_df")
  expect_error(
    ris_enrich(data.frame(title = "x", author = "y")),
    "TI or T1"
  )
  expect_error(ris_enrich(ris_df(TI = "x"), fields = "colour"), "unknown field")
  expect_error(ris_enrich(ris_df(TI = "x"), providers = "scopus"),
               "unknown provider")
  expect_error(enrich_report(ris_df(TI = "x")), "did not come from ris_enrich")
})

test_that("a summary message is given", {
  df <- ris_df(TI = "Cash transfers and schooling")
  expect_message(
    ris_enrich(df, providers = list(fixed_provider("crossref", NULL)),
               progress = FALSE),
    "1 records, 0 fields filled"
  )
})
