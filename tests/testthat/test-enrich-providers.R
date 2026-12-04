# ============================================================================
#  Provider internals: normalising each API's JSON, DOI and JATS clean-up,
#  author names, and the HTTP layer's 404-versus-failure distinction. JSON
#  bodies here are trimmed copies of real API responses; httr2's mocked
#  responses stand in for the network.
# ============================================================================

test_that("DOIs are stripped to the bare form and compared case-insensitively", {
  expect_equal(clean_doi("https://doi.org/10.1/ABC"), "10.1/ABC")
  expect_equal(clean_doi("http://dx.doi.org/10.1/abc"), "10.1/abc")
  expect_equal(clean_doi("doi:10.1/abc"), "10.1/abc")
  expect_equal(clean_doi("DOI: 10.1/abc "), "10.1/abc")
  expect_true(is.na(clean_doi("")))
  expect_true(is.na(clean_doi(NULL)))
  expect_equal(doi_key("https://doi.org/10.1/ABC"), doi_key("10.1/abc"))
})

test_that("JATS markup is stripped from CrossRef abstracts", {
  x <- paste0(
    "<jats:title>Abstract</jats:title><jats:p>Cash transfers ",
    "<jats:italic>raise</jats:italic> enrolment &amp; attendance.</jats:p>",
    "\n<jats:p>Second paragraph.</jats:p>"
  )
  expect_equal(
    strip_jats(x),
    "Cash transfers raise enrolment & attendance. Second paragraph."
  )
  expect_true(is.na(strip_jats("<jats:p> </jats:p>")))
  expect_true(is.na(strip_jats(NULL)))
})

test_that("CrossRef authors come out as 'Family, Given'", {
  m <- list(
    DOI = "10.1/X",
    title = list("A title"),
    author = list(
      list(given = "Lucas", family = "Sempé"),
      list(family = "Mononym"),
      list(name = "The Study Group")
    ),
    issued = list(`date-parts` = list(list(2022L, 3L))),
    `container-title` = list("Journal"),
    page = "10-20",
    ISBN = list("978-0-00")
  )
  cand <- crossref_normalise(m)
  expect_equal(cand$authors, c("Sempé, Lucas", "Mononym", "The Study Group"))
  expect_equal(cand$year, 2022L)
  expect_equal(cand$doi, "10.1/X")
  expect_equal(cand$journal, "Journal")
  expect_equal(cand$external_ids, c(isbn = "978-0-00"))
})

test_that("display names are inverted with the documented heuristic", {
  expect_equal(
    display_names_to_ris(c("Massimo Aria", "Ludo van der Berg", "Cher",
                           "Aria, Massimo", "Martin Luther King Jr")),
    c("Aria, Massimo", "van der Berg, Ludo", "Cher", "Aria, Massimo",
      "King Jr, Martin Luther")
  )
})

test_that("OpenAlex works are normalised, abstract un-inverted", {
  w <- list(
    id = "https://openalex.org/W1",
    doi = "https://doi.org/10.1/abc",
    display_name = "A title",
    publication_year = 2020L,
    authorships = list(list(author = list(display_name = "Massimo Aria"))),
    abstract_inverted_index = list(
      cash = list(1L), Unconditional = list(0L), transfers = list(2L, 4L),
      and = list(3L)
    ),
    primary_location = list(source = list(
      display_name = "Journal of Things", host_organization_name = "Elsevier"
    )),
    biblio = list(volume = "11", issue = "4", first_page = "959",
                  last_page = "975"),
    language = "en",
    ids = list(openalex = "https://openalex.org/W1",
               pmid = "https://pubmed.ncbi.nlm.nih.gov/123")
  )
  cand <- openalex_normalise(w)
  expect_equal(cand$abstract, "Unconditional cash transfers and transfers")
  expect_equal(cand$doi, "10.1/abc")
  expect_equal(cand$authors, "Aria, Massimo")
  expect_equal(cand$pages, "959-975")
  expect_equal(cand$publisher, "Elsevier")
  expect_equal(cand$external_ids, c(openalex = "W1", pmid = "123"))
})

test_that("an OpenAlex end page alone is kept as an end page", {
  cand <- openalex_normalise(list(display_name = "x",
                                  biblio = list(last_page = "218")))
  expect_equal(pages_to_tags(cand$pages), c(endpage = "218"))
})

test_that("Semantic Scholar papers are normalised", {
  p <- list(
    title = "A title",
    year = 2019L,
    abstract = "An abstract.",
    authors = list(list(name = "Esther Duflo")),
    externalIds = list(DOI = "10.1/S2", PubMed = "999", CorpusId = 42L),
    venue = "Venue name",
    journal = list(name = "Journal name", volume = "3", pages = "1-9")
  )
  cand <- s2_normalise(p)
  expect_equal(cand$authors, "Duflo, Esther")
  expect_equal(cand$journal, "Journal name")
  expect_equal(cand$doi, "10.1/S2")
  expect_equal(cand$external_ids, c(pmid = "999", s2 = "42"))
})

test_that("a 404 is not found; other statuses are failures", {
  cfg <- test_enrich_cfg()
  httr2::local_mocked_responses(function(req) httr2::response(status_code = 404))
  expect_null(crossref_lookup(list(doi = "10.1/none"), cfg))

  httr2::local_mocked_responses(function(req) {
    httr2::response(status_code = 503, body = charToRaw("Service Unavailable"))
  })
  expect_error(crossref_lookup(list(doi = "10.1/x"), cfg), "HTTP 503")
  expect_error(s2_lookup(list(doi = "10.1/x"), cfg), "HTTP 503")
  expect_error(
    openalex_lookup(list(doi = NA, title = "Some title here"), cfg),
    "HTTP 503"
  )
})

test_that("a CrossRef title search returns every candidate, unfiltered", {
  cfg <- test_enrich_cfg()
  seen <- NULL
  httr2::local_mocked_responses(function(req) {
    seen <<- req$url
    httr2::response_json(body = list(message = list(items = list(
      list(DOI = "10.1/a", title = list("Erratum: Real title")),
      list(DOI = "10.1/b", title = list("Real title"))
    ))))
  })
  hits <- crossref_lookup(
    list(doi = NA, title = "Real title", authors = c("Smith, J")), cfg
  )
  expect_length(hits, 2)
  expect_equal(hits[[2]]$doi, "10.1/b")
  expect_match(seen, "query.bibliographic=Real%20title")
  expect_match(seen, "rows=5")
})

test_that("a CrossRef title search selects only fields CrossRef accepts", {
  # CrossRef rejects the whole search (HTTP 400, select-not-available) if any
  # select field is unknown; `language` was one, and broke every title search
  cfg <- test_enrich_cfg()
  seen <- NULL
  httr2::local_mocked_responses(function(req) {
    seen <<- req$url
    httr2::response_json(body = list(message = list(items = list())))
  })
  crossref_lookup(list(doi = NA, title = "Real title"), cfg)
  sel <- httr2::url_parse(seen)$query$select
  expect_setequal(
    strsplit(sel, ",", fixed = TRUE)[[1]],
    c("DOI", "title", "author", "issued", "abstract", "container-title",
      "volume", "issue", "page", "publisher", "URL", "ISBN")
  )
  expect_false(grepl("language", sel, fixed = TRUE))
})

test_that("a CrossRef DOI is URL-encoded and the email sent as mailto", {
  cfg <- test_enrich_cfg()
  cfg$email <- "someone@example.org"
  seen <- NULL
  httr2::local_mocked_responses(function(req) {
    seen <<- req
    httr2::response_json(body = list(message = list(
      DOI = "10.1/a(b)", title = list("T")
    )))
  })
  cand <- crossref_lookup(list(doi = "https://doi.org/10.1/a(b)"), cfg)
  expect_equal(cand$doi, "10.1/a(b)")
  # httr2 normalises %2F back to "/", which CrossRef accepts; what matters is
  # that characters with URL meaning (?, #, parentheses) stay encoded
  expect_match(seen$url, "works/10.1/a%28b%29?", fixed = TRUE)
  expect_match(seen$url, "mailto=someone%40example.org")
  expect_match(seen$options$useragent, "mailto:someone@example.org")
})

test_that("an OpenAlex DOI is fetched as a (free) singleton, not a filter", {
  cfg <- test_enrich_cfg()
  cfg$openalex_api_key <- "KEY"
  seen <- NULL
  httr2::local_mocked_responses(function(req) {
    seen <<- req$url
    httr2::response_json(body = list(
      id = "https://openalex.org/W1", doi = "https://doi.org/10.1/abc",
      display_name = "A title"
    ))
  })
  cand <- openalex_lookup(list(doi = "https://doi.org/10.1/ABC"), cfg)
  expect_equal(cand$doi, "10.1/abc")
  expect_match(seen, "api.openalex.org/works/doi:10.1/ABC?", fixed = TRUE)
  expect_false(grepl("filter=", seen, fixed = TRUE))
  expect_match(seen, "api_key=KEY", fixed = TRUE)

  httr2::local_mocked_responses(function(req) httr2::response(status_code = 404))
  expect_null(openalex_lookup(list(doi = "10.1/none"), cfg))
})

test_that("a 429 is retried only if the wait it asks for is short", {
  # OpenAlex once sent Retry-After: 78755 (about 22 hours) for a used-up
  # daily allowance, and httr2 waited. (Tested on the decision itself:
  # httr2's mocked responses bypass the retry loop.)
  r429 <- function(wait) {
    httr2::response(status_code = 429,
                    headers = if (is.null(wait)) list() else list(`Retry-After` = wait))
  }
  expect_false(enrich_is_transient(r429("78755")))
  expect_false(enrich_is_transient(r429("61")))
  expect_true(enrich_is_transient(r429("60")))
  expect_true(enrich_is_transient(r429("0")))
  expect_true(enrich_is_transient(r429(NULL)))
  expect_true(enrich_is_transient(httr2::response(status_code = 503)))
  expect_false(enrich_is_transient(httr2::response(status_code = 400)))
})

test_that("a 429 asking for a long wait becomes a quota error", {
  cfg <- test_enrich_cfg()
  httr2::local_mocked_responses(function(req) {
    httr2::response(status_code = 429, headers = list(`Retry-After` = "78755"),
                    body = charToRaw("Too Many Requests"))
  })
  err <- tryCatch(openalex_lookup(list(doi = NA, title = "Some title here"), cfg),
                  error = function(e) e)
  expect_s3_class(err, "ristools_quota_exhausted")
  expect_equal(err$status, 429L)
  expect_match(conditionMessage(err), "HTTP 429")
  expect_match(conditionMessage(err), "21.9 hours")
  expect_match(conditionMessage(err), "Too Many Requests")

  # a short-wait 429 that survives its retries is an ordinary failure
  httr2::local_mocked_responses(function(req) {
    httr2::response(status_code = 429, headers = list(`Retry-After` = "2"))
  })
  err <- tryCatch(openalex_lookup(list(doi = NA, title = "Some title here"), cfg),
                  error = function(e) e)
  expect_s3_class(err, "ristools_http_error")
  expect_false(inherits(err, "ristools_quota_exhausted"))
})

test_that("enrich_http_error() marks only long-wait 429s as quota exhausted", {
  expect_s3_class(enrich_http_error("x", 429L, 3600), "ristools_quota_exhausted")
  expect_false(inherits(enrich_http_error("x", 429L, 5), "ristools_quota_exhausted"))
  expect_false(inherits(enrich_http_error("x", 429L, NA), "ristools_quota_exhausted"))
  expect_false(inherits(enrich_http_error("x", 503L, 3600), "ristools_quota_exhausted"))
  expect_s3_class(enrich_http_error("x", 503L), "ristools_http_error")
  expect_equal(enrich_format_wait(78755), "21.9 hours")
  expect_equal(enrich_format_wait(300), "5 minutes")
  expect_equal(enrich_format_wait(12), "12 seconds")
  expect_equal(enrich_format_wait(1.2), "1 second")
  expect_equal(enrich_format_wait(0.3), "under a second")
})

# trimmed from OpenAlex's documented /rate-limit response
rate_limit_body <- function(remaining = 0.95, prepaid = 0) {
  list(api_key = "abc...xyz", rate_limit = list(
    daily_budget_usd = 1, daily_used_usd = 1 - remaining,
    daily_remaining_usd = remaining, prepaid_balance_usd = prepaid,
    prepaid_remaining_usd = prepaid, resets_at = "2026-12-04T00:00:00.000Z",
    resets_in_seconds = 43200,
    endpoint_costs_usd = list(singleton = 0, list = 0.0001, search = 0.001)
  ))
}

test_that("the OpenAlex key check reads the budget from /rate-limit", {
  cfg <- test_enrich_cfg()
  seen <- NULL
  httr2::local_mocked_responses(function(req) {
    seen <<- req$url
    httr2::response_json(body = rate_limit_body(prepaid = 5))
  })
  chk <- openalex_check_key("MYKEY", cfg)
  expect_match(seen, "api.openalex.org/rate-limit?api_key=MYKEY", fixed = TRUE)
  expect_equal(chk$status, "ok")
  expect_equal(chk$daily_remaining, 0.95)
  expect_equal(chk$daily_budget, 1)
  expect_equal(chk$prepaid_remaining, 5)
  expect_equal(chk$resets_in, 43200)
  expect_equal(chk$search_cost, 0.001)
  expect_equal(chk$singleton_cost, 0)

  # fields missing from the response come back NA, not an error
  httr2::local_mocked_responses(function(req) httr2::response_json(body = list(x = 1)))
  chk <- openalex_check_key("MYKEY", cfg)
  expect_equal(chk$status, "ok")
  expect_true(is.na(chk$daily_remaining))
})

test_that("the OpenAlex key check tells a rejected key from an outage", {
  cfg <- test_enrich_cfg()
  httr2::local_mocked_responses(function(req) {
    httr2::response(status_code = 401, body = charToRaw("Invalid API key"))
  })
  chk <- openalex_check_key("BAD", cfg)
  expect_equal(chk$status, "rejected")
  expect_match(chk$message, "HTTP 401")

  httr2::local_mocked_responses(function(req) httr2::response(status_code = 503))
  expect_equal(openalex_check_key("KEY", cfg)$status, "failed")
})

test_that("an OpenAlex title search defuses filter syntax", {
  cfg <- test_enrich_cfg()
  cfg$openalex_api_key <- "KEY"
  seen <- NULL
  httr2::local_mocked_responses(function(req) {
    seen <<- req$url
    httr2::response_json(body = list(results = list()))
  })
  expect_length(
    openalex_lookup(list(doi = NA, title = "Land, Tenure AND Investment: Kenya"),
                    cfg),
    0
  )
  decoded <- utils::URLdecode(seen)
  expect_match(decoded, "title.search:land tenure and investment kenya",
               fixed = TRUE)
  expect_match(decoded, "api_key=KEY", fixed = TRUE)
})

test_that("the email goes to CrossRef only", {
  cfg <- test_enrich_cfg()
  cfg$email <- "someone@example.org"
  seen <- NULL
  httr2::local_mocked_responses(function(req) {
    seen <<- req
    httr2::response_json(body = list(results = list()))
  })
  openalex_lookup(list(doi = NA, title = "Some title here"), cfg)
  expect_false(grepl("someone", seen$url, fixed = TRUE))
  expect_false(grepl("mailto", seen$options$useragent, fixed = TRUE))
})

test_that("the Semantic Scholar key goes in a header", {
  cfg <- test_enrich_cfg()
  cfg$s2_api_key <- "S2KEY"
  cfg$email <- "someone@example.org"
  seen <- NULL
  httr2::local_mocked_responses(function(req) {
    seen <<- req
    httr2::response_json(body = list(data = list()))
  })
  s2_lookup(list(doi = NA, title = "Cost-effectiveness of feeding"), cfg)
  expect_equal(seen$headers$`x-api-key`, "S2KEY")
  expect_false(grepl("mailto", seen$options$useragent, fixed = TRUE))
  expect_match(utils::URLdecode(seen$url), "query=Cost effectiveness of feeding",
               fixed = TRUE)
})
