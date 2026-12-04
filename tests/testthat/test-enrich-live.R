# ============================================================================
#  Live smoke tests against the real APIs. Opt-in: they need the network, they
#  are subject to rate limits, and OpenAlex usage counts against a key's
#  allowance. Run with
#
#    Sys.setenv(RISTOOLS_LIVE_TESTS = "true"); devtools::test(filter = "live")
#
#  The OpenAlex test also needs OPENALEX_API_KEY; Semantic Scholar uses
#  SEMANTIC_SCHOLAR_API_KEY if set. A few requests per provider in total.
# ============================================================================

skip_unless_live <- function() {
  skip_on_cran()
  skip_if_not(
    identical(Sys.getenv("RISTOOLS_LIVE_TESTS"), "true"),
    "set RISTOOLS_LIVE_TESTS=true to run live API tests"
  )
  skip_if_offline()
}

live_cfg <- function() {
  list(
    email = getOption("ristools.email", ""),
    s2_api_key = Sys.getenv("SEMANTIC_SCHOLAR_API_KEY", ""),
    openalex_api_key = Sys.getenv("OPENALEX_API_KEY", ""),
    timeout = 20,
    max_tries = 3L,
    search_rows = 5L
  )
}

# Aria & Cuccurullo (2017), bibliometrix; in all three services
live_doi <- "10.1016/j.joi.2017.08.007"
live_title <- "bibliometrix: An R-tool for comprehensive science mapping analysis"

test_that("CrossRef resolves a DOI and finds it by title", {
  skip_unless_live()
  cand <- crossref_lookup(list(doi = live_doi), live_cfg())
  expect_true(accept_doi_verify(live_title, cand$title))
  expect_true("Aria, Massimo" %in% cand$authors)
  expect_equal(cand$year, 2017L)

  hits <- crossref_lookup(
    list(doi = NA, title = live_title, authors = "Aria, Massimo"), live_cfg()
  )
  expect_true(any(vapply(hits, function(h) doi_key(h$doi) == live_doi,
                         logical(1))))
})

test_that("Semantic Scholar resolves a DOI", {
  skip_unless_live()
  cand <- s2_lookup(list(doi = live_doi), live_cfg())
  expect_true(accept_doi_verify(live_title, cand$title))
  expect_equal(cand$year, 2017L)
})

test_that("OpenAlex resolves a DOI and rebuilds the abstract", {
  skip_unless_live()
  skip_if(!nzchar(Sys.getenv("OPENALEX_API_KEY")), "no OPENALEX_API_KEY")
  cand <- openalex_lookup(list(doi = live_doi), live_cfg())
  expect_true(accept_doi_verify(live_title, cand$title))
  expect_true(nzchar(cand$abstract))
  expect_equal(doi_key(cand$doi), live_doi)
})

test_that("the OpenAlex key check reads a real /rate-limit response", {
  # free: /rate-limit doesn't count against the key's budget. This is the
  # check that the field names openalex_check_key() reads are the real ones.
  skip_unless_live()
  skip_if(!nzchar(Sys.getenv("OPENALEX_API_KEY")), "no OPENALEX_API_KEY")
  chk <- openalex_check_key(Sys.getenv("OPENALEX_API_KEY"), live_cfg())
  expect_equal(chk$status, "ok")
  expect_false(is.na(chk$daily_remaining))
  expect_false(is.na(chk$daily_budget))
  expect_false(is.na(chk$resets_in))
  expect_false(is.na(chk$search_cost))
  expect_equal(openalex_check_key("not-a-real-key-000", live_cfg())$status,
               "rejected")
})

test_that("ris_enrich() fills a thin record end to end", {
  skip_unless_live()
  df <- data.frame(TY = "JOUR", TI = live_title, DO = live_doi,
                   stringsAsFactors = FALSE)
  out <- suppressMessages(ris_enrich(df, providers = "crossref",
                                     progress = FALSE, cache = FALSE))
  rep <- enrich_report(out)
  expect_true("doi_verified" %in% rep$action)
  expect_false(is.na(out$JO))
  expect_equal(out$PY, "2017")
})
