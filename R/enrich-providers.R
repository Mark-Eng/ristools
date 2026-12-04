# ============================================================================
#  Enrichment providers: CrossRef, OpenAlex, Semantic Scholar
#
#  Ported from sr-platform's app/enrichment/providers.py. A provider is a list
#  with a `name` and a `lookup` function taking one query and doing the one
#  network round-trip:
#
#    query = list(doi = , title = , authors = , year = )
#      - a DOI query (doi set) returns one candidate, or NULL if the provider
#        does not hold that DOI;
#      - a title query (doi NULL) returns a list of up to 5 candidates, best
#        first, unfiltered. Choosing among them is ris_enrich()'s job, so the
#        title-matching rules live in one place (title-match.R) rather than
#        three.
#
#  `lookup` is the seam the tests replace. Anything it raises is a *failure*
#  (API down, rate-limited, refused), which ris_enrich() counts and reports;
#  only NULL / an empty list means "not found". sr-platform turned every HTTP
#  error into "no match", which made an outage look like a corpus of records
#  nobody had heard of.
# ============================================================================

enrich_provider_names <- function() {
  c("crossref", "openalex", "semantic_scholar")
}


# a provider object from a lookup function. Internal: ris_enrich() also accepts
# these directly, which is how the tests inject fakes.
new_enrich_provider <- function(name, lookup, cacheable = FALSE) {
  if (!is.character(name) || length(name) != 1 || !nzchar(name)) {
    stop("a provider needs a single, non-empty name", call. = FALSE)
  }
  if (!is.function(lookup)) {
    stop("provider '", name, "' needs a lookup function", call. = FALSE)
  }
  structure(
    list(name = name, lookup = lookup, cacheable = isTRUE(cacheable)),
    class = "ristools_provider"
  )
}


# ris_enrich()'s `providers` argument -> list of provider objects, in order.
# Elements may be built-in names or provider-like lists (name + lookup).
build_enrich_providers <- function(providers, cfg) {
  if (inherits(providers, "ristools_provider") ||
      (is.list(providers) && !is.null(providers$lookup))) {
    providers <- list(providers)
  }
  out <- lapply(providers, function(p) {
    if (is.character(p)) {
      if (length(p) != 1 || !(p %in% enrich_provider_names())) {
        stop(
          "unknown provider '", paste(p, collapse = ", "), "'. Use one or more of ",
          paste0("\"", enrich_provider_names(), "\"", collapse = ", "), ".",
          call. = FALSE
        )
      }
      lookup <- switch(
        p,
        crossref = function(query) crossref_lookup(query, cfg),
        openalex = function(query) openalex_lookup(query, cfg),
        semantic_scholar = function(query) s2_lookup(query, cfg)
      )
      return(new_enrich_provider(p, lookup, cacheable = TRUE))
    }
    if (is.list(p) && is.function(p$lookup)) {
      return(new_enrich_provider(as.character(p$name), p$lookup, FALSE))
    }
    stop(
      "each provider must be a provider name or a list(name =, lookup =)",
      call. = FALSE
    )
  })
  nm <-vapply(out, `[[`, character(1), "name")
  if (anyDuplicated(nm)) {
    stop("provider names must be unique: ", paste(unique(nm[duplicated(nm)]),
      collapse = ", "), call. = FALSE)
  }
  out
}


# ----------------------------------------------------------------------------
#  DOIs and text clean-up
# ----------------------------------------------------------------------------

# "https://doi.org/10.1/ABC" -> "10.1/ABC". Case is kept: that is what gets
# written. Compare with doi_key().
clean_doi <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x[1])) {
    return(NA_character_)
  }
  x <- trimws(as.character(x[1]))
  x <- sub("^(https?://(dx\\.)?doi\\.org/|doi:\\s*)", "", x, ignore.case = TRUE)
  x <- trimws(x)
  if (nzchar(x)) x else NA_character_
}


# a DOI's identity: DOIs are case-insensitive
doi_key <- function(x) {
  tolower(clean_doi(x))
}


# CrossRef wraps abstracts in JATS XML, usually opening with a
# <jats:title>Abstract</jats:title> heading. Strip the heading, then the tags,
# then decode the handful of entities left behind and tidy the whitespace.
strip_jats <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x[1])) {
    return(NA_character_)
  }
  x <- as.character(x[1])
  x <- sub(
    "^\\s*<jats:title>\\s*(abstract|summary)\\s*</jats:title>",
    "",
    x,
    ignore.case = TRUE
  )
  x <- gsub("<[^>]+>", " ", x)
  entities <- c(
    "&lt;" = "<", "&gt;" = ">", "&quot;" = "\"", "&#39;" = "'",
    "&apos;" = "'", "&nbsp;" = " ", "&amp;" = "&"
  )
  for (e in names(entities)) {
    x <- gsub(e, entities[[e]], x, fixed = TRUE)
  }
  x <- trimws(gsub("[[:space:]]+", " ", x))
  # tag removal leaves a space before punctuation that followed a tag
  x <- gsub(" ([.,;:])", "\\1", x)
  if (nzchar(x)) x else NA_character_
}


# first non-empty string of a JSON array or scalar
json_first <- function(x) {
  if (is.null(x) || length(x) == 0) {
    return(NA_character_)
  }
  v <- unlist(x, use.names = FALSE)
  v <- trimws(as.character(v[!is.na(v)]))
  v <- v[nzchar(v)]
  if (length(v)) v[1] else NA_character_
}


json_int <- function(x) {
  if (is.null(x) || length(x) == 0) {
    return(NA_integer_)
  }
  suppressWarnings(as.integer(unlist(x)[1]))
}


# An empty-ish candidate. Every field is NA unless the provider supplies it;
# authors are a character vector in "Family, Given" form.
new_candidate <- function(provider, ...) {
  fields <- list(
    provider = provider,
    doi = NA_character_,
    title = NA_character_,
    authors = character(0),
    year = NA_integer_,
    abstract = NA_character_,
    journal = NA_character_,
    volume = NA_character_,
    issue = NA_character_,
    pages = NA_character_,
    publisher = NA_character_,
    url = NA_character_,
    language = NA_character_,
    external_ids = character(0)
  )
  supplied <- list(...)
  for (nm in names(supplied)) {
    v <- supplied[[nm]]
    if (!is.null(v) && length(v)) {
      fields[[nm]] <- v
    }
  }
  fields
}


# OpenAlex and Semantic Scholar give a display name, "Massimo Aria". RIS wants
# "Aria, Massimo". This reuses oa_invert_name() (see openalex.R): last token is
# the family name, plus lower-case particles and Jr/Sr/II suffixes. It is a
# heuristic, and wrong for names stored family-name first ("Wang Xiaoming").
display_names_to_ris <- function(x) {
  x <- trimws(as.character(x))
  x <- x[!is.na(x) & nzchar(x)]
  vapply(x, oa_invert_name, character(1), USE.NAMES = FALSE)
}


# ----------------------------------------------------------------------------
#  HTTP
#
#  One helper for all three APIs: user agent, timeout, per-provider throttle,
#  retries with backoff on 429/5xx (honouring Retry-After), and no automatic
#  error so the caller can tell 404 (not found) from everything else.
# ----------------------------------------------------------------------------

enrich_user_agent <- function(email) {
  ver <- tryCatch(
    as.character(utils::packageVersion("ristools")),
    error = function(e) "dev"
  )
  base <- paste0("ristools/", ver, " (https://github.com/Mark-Eng/ristools")
  if (!is.null(email) && nzchar(email)) {
    paste0(base, "; mailto:", email, ")")
  } else {
    paste0(base, ")")
  }
}


# Longest Retry-After, in seconds, worth waiting for. A per-second rate limit
# asks for a second or two; a used-up daily allowance asks for the hours until
# it resets (OpenAlex sent 78755 s once, and httr2 dutifully sat there for most
# of a day). Anything longer is treated as "this provider is done for today".
enrich_max_retry_wait <- function() 60


# "21.9 hours", "5 minutes", "12 seconds", "1 second", "under a second"
enrich_format_wait <- function(secs) {
  if (secs >= 7200) {
    paste(format(round(secs / 3600, 1), nsmall = 1), "hours")
  } else if (secs >= 120) {
    paste(round(secs / 60), "minutes")
  } else if (secs < 1) {
    "under a second"
  } else if (round(secs) == 1) {
    "1 second"
  } else {
    paste(round(secs), "seconds")
  }
}


# An HTTP failure as a condition the run can act on: `status` lets the OpenAlex
# key check tell a rejected key from an outage, and class
# "ristools_quota_exhausted" (an HTTP 429 asking for a wait longer than
# enrich_max_retry_wait()) makes ris_enrich() drop the provider at once rather
# than after five more refusals.
enrich_http_error <- function(message, status = NA_integer_,
                              retry_after = NA_real_) {
  quota <- identical(as.integer(status), 429L) && !is.na(retry_after) &&
    retry_after > enrich_max_retry_wait()
  structure(
    class = c(if (quota) "ristools_quota_exhausted", "ristools_http_error",
              "error", "condition"),
    list(message = message, call = NULL, status = as.integer(status),
         retry_after = retry_after)
  )
}


# Retry-After in seconds, or NA if absent or unreadable
enrich_retry_after <- function(resp) {
  v <- tryCatch(httr2::resp_retry_after(resp), error = function(e) NA_real_)
  if (length(v) != 1 || !is.numeric(v)) NA_real_ else as.numeric(v)
}


# Worth retrying? 5xx, and a 429 unless it asks for a long wait: httr2 honours
# Retry-After whatever its length, overriding `backoff`. (Apart from
# enrich_http_get() so it can be tested: httr2's mocked responses skip the
# retry loop.)
enrich_is_transient <- function(resp) {
  status <- httr2::resp_status(resp)
  if (status == 429L) {
    wait <- enrich_retry_after(resp)
    return(is.na(wait) || wait <= enrich_max_retry_wait())
  }
  status %in% c(500L, 502L, 503L, 504L)
}


# throttle at `rate` requests per second with no burst allowance: a bucket of
# ceiling(rate) tokens, refilled over ceiling(rate) / rate seconds
enrich_http_get <- function(url, query = list(), headers = list(), cfg,
                            realm, rate) {
  req <- httr2::request(url)
  query <- query[!vapply(query, function(v) is.null(v) || !length(v) ||
    all(is.na(v)), logical(1))]
  if (length(query)) {
    req <- do.call(httr2::req_url_query, c(list(req), query))
  }
  if (length(headers)) {
    req <- do.call(httr2::req_headers, c(list(req), headers))
  }
  # the email goes to CrossRef only (its polite pool reads the User-Agent's
  # mailto); OpenAlex and Semantic Scholar get the bare user agent
  ua_email <- if (startsWith(realm, "crossref")) cfg$email else ""
  req <- httr2::req_user_agent(req, enrich_user_agent(ua_email))
  req <- httr2::req_timeout(req, cfg$timeout)
  capacity <- max(1, ceiling(rate))
  req <- httr2::req_throttle(
    req,
    capacity = capacity,
    fill_time_s = capacity / rate,
    realm = paste0("ristools-", realm)
  )
  req <- httr2::req_retry(
    req,
    max_tries = cfg$max_tries,
    is_transient = enrich_is_transient,
    backoff = function(i) min(2^i, 30)
  )
  req <- httr2::req_error(req, is_error = function(resp) FALSE)
  resp <- httr2::req_perform(req)

  status <- httr2::resp_status(resp)
  if (status == 404L) {
    return(NULL)
  }
  if (status >= 400L) {
    detail <- tryCatch(
      substr(httr2::resp_body_string(resp), 1, 200),
      error = function(e) ""
    )
    detail <- gsub("[[:space:]]+", " ", detail)
    wait <- if (status == 429L) enrich_retry_after(resp) else NA_real_
    long_wait <- !is.na(wait) && wait > enrich_max_retry_wait()
    stop(enrich_http_error(
      paste0(
        "HTTP ", status, " from ", url,
        if (long_wait) {
          paste0(": the server asks to wait ", enrich_format_wait(wait),
                 " before trying again, which usually means the daily ",
                 "allowance is used up")
        },
        if (nzchar(detail)) paste0(if (long_wait) " (" else ": ", detail,
                                   if (long_wait) ")")
      ),
      status = status,
      retry_after = wait
    ))
  }
  httr2::resp_body_json(resp, simplifyVector = FALSE)
}


# ----------------------------------------------------------------------------
#  CrossRef  (https://api.crossref.org)
#
#  Polite pool: a mailto parameter and a mailto in the User-Agent. Limits as of
#  July 2026: single-record requests 5/s public, 10/s polite; list (search)
#  requests 1/s public, 3/s polite.
# ----------------------------------------------------------------------------

# Fields requested from a CrossRef search (the /works list route). Only names
# CrossRef allows in `select` may appear: one it doesn't know fails the whole
# request with HTTP 400 "select-not-available". `language` is such a field
# (it is in full records but not selectable), and listing it once made every
# title search fail. Single-DOI lookups take no `select` and still return the
# language.
crossref_select <- function() {
  paste(
    "DOI", "title", "author", "issued", "abstract", "container-title",
    "volume", "issue", "page", "publisher", "URL", "ISBN",
    sep = ","
  )
}

# requests per second CrossRef allows: "single" (one work by DOI) or "list"
# (a search), in the polite pool (with an email) or the public one
crossref_rate <- function(kind = c("single", "list"), polite) {
  kind <- match.arg(kind)
  if (kind == "single") {
    if (polite) 10 else 5
  } else {
    if (polite) 3 else 1
  }
}


crossref_lookup <- function(query, cfg) {
  polite <- !is.null(cfg$email) && nzchar(cfg$email)
  mailto <- if (polite) list(mailto = cfg$email) else list()
  doi <- clean_doi(query$doi)
  if (!is.na(doi)) {
    body <- enrich_http_get(
      paste0(
        "https://api.crossref.org/works/",
        utils::URLencode(doi, reserved = TRUE)
      ),
      query = mailto,
      cfg = cfg,
      realm = "crossref-single",
      rate = crossref_rate("single", polite)
    )
    if (is.null(body) || !is.list(body$message)) {
      return(NULL)
    }
    return(crossref_normalise(body$message))
  }
  if (is.null(query$title) || is.na(query$title)) {
    return(list())
  }
  q <- c(
    list(
      query.bibliographic = query$title,
      rows = cfg$search_rows,
      select = crossref_select()
    ),
    if (length(query$authors)) {
      list(query.author = paste(query$authors, collapse = " "))
    },
    mailto
  )
  body <- enrich_http_get(
    "https://api.crossref.org/works",
    query = q,
    cfg = cfg,
    realm = "crossref-list",
    rate = crossref_rate("list", polite)
  )
  items <- body$message$items
  if (is.null(items)) {
    return(list())
  }
  lapply(Filter(is.list, items), crossref_normalise)
}


crossref_normalise <- function(m) {
  authors <- vapply(
    m$author %||% list(),
    function(a) {
      family <- json_first(a$family)
      given <- json_first(a$given)
      if (!is.na(family) && !is.na(given)) {
        paste0(family, ", ", given)
      } else if (!is.na(family)) {
        family
      } else {
        json_first(a$name)
      }
    },
    character(1)
  )
  authors <- authors[!is.na(authors)]
  year <- NA_integer_
  parts <- m$issued$`date-parts`
  if (length(parts) && length(parts[[1]])) {
    year <- json_int(parts[[1]][[1]])
  }
  isbn <- json_first(m$ISBN)
  new_candidate(
    "crossref",
    doi = clean_doi(m$DOI),
    title = json_first(m$title),
    authors = authors,
    year = year,
    abstract = strip_jats(m$abstract),
    journal = json_first(m$`container-title`),
    volume = json_first(m$volume),
    issue = json_first(m$issue),
    pages = json_first(m$page),
    publisher = json_first(m$publisher),
    url = json_first(m$URL),
    language = json_first(m$language),
    external_ids = if (!is.na(isbn)) c(isbn = isbn)
  )
}


# ----------------------------------------------------------------------------
#  OpenAlex  (https://api.openalex.org)
#
#  Since February 2026 OpenAlex wants an API key (api_key parameter). The old
#  mailto "polite pool" is gone and mailto is ignored, so the email is not sent.
#  Usage is priced per request against a daily budget ($0.10 without a key, $1
#  with a free one, as of late 2026), resetting at midnight UTC; usage beyond
#  it is billed to the key's owner. A single work fetched by ID or DOI
#  ("singleton") costs nothing, a filtered list $0.0001, a search $0.001, so
#  DOIs are looked up as singletons and title searches are what use the budget.
#  10 requests/s without a key, more with one; 5/s is used here.
# ----------------------------------------------------------------------------

openalex_select <- function() {
  paste(
    "id", "doi", "title", "display_name", "publication_year", "authorships",
    "abstract_inverted_index", "primary_location", "biblio", "language", "ids",
    sep = ","
  )
}


openalex_lookup <- function(query, cfg) {
  key <- if (nzchar(cfg$openalex_api_key)) {
    list(api_key = cfg$openalex_api_key)
  } else {
    list()
  }
  doi <- clean_doi(query$doi)
  if (!is.na(doi)) {
    # a singleton (/works/doi:...), which is free, rather than the filter
    # ?filter=doi:..., which is billed as a list query; an unknown DOI is a 404
    body <- enrich_http_get(
      paste0(
        "https://api.openalex.org/works/doi:",
        utils::URLencode(doi, reserved = TRUE)
      ),
      query = c(list(select = openalex_select()), key),
      cfg = cfg,
      realm = "openalex",
      rate = 5
    )
    if (is.null(body) || !is.list(body) || !length(body)) {
      return(NULL)
    }
    return(openalex_normalise(body))
  }
  if (is.null(query$title) || is.na(query$title)) {
    return(list())
  }
  # Commas separate filters and "|" means OR inside a filter value, so both
  # would break the query; ":" and quotes likewise. Lower-casing stops a title
  # word such as AND or NOT being read as a boolean operator.
  q_title <- tolower(gsub("[,|:\"()]+", " ", query$title))
  q_title <- trimws(gsub("[[:space:]]+", " ", q_title))
  body <- enrich_http_get(
    "https://api.openalex.org/works",
    query = c(
      list(filter = paste0("title.search:", q_title),
           `per-page` = cfg$search_rows, select = openalex_select()),
      key
    ),
    cfg = cfg,
    realm = "openalex",
    rate = 5
  )
  res <- body$results
  if (is.null(res)) {
    return(list())
  }
  lapply(Filter(is.list, res), openalex_normalise)
}


# Ask OpenAlex about a key before a run: /rate-limit costs nothing and reports
# the key's budget. Returns list(status = "ok" | "rejected" | "failed",
# message, and for "ok" the numbers below, NA where the response lacks them).
# The fields are read leniently (inside `rate_limit`, or at the top level)
# because the response format was taken from OpenAlex's docs and user reports
# in late 2026, not a published schema.
openalex_check_key <- function(key, cfg) {
  body <- tryCatch(
    enrich_http_get(
      "https://api.openalex.org/rate-limit",
      query = list(api_key = key),
      cfg = cfg,
      realm = "openalex",
      rate = 5
    ),
    error = function(e) e
  )
  if (inherits(body, "error")) {
    status <- if (inherits(body, "ristools_http_error")) body$status else NA
    rejected <- !is.na(status) && (status %in% c(401L, 403L) ||
      (status == 400L && grepl("key", conditionMessage(body),
                               ignore.case = TRUE)))
    return(list(status = if (rejected) "rejected" else "failed",
                message = conditionMessage(body)))
  }
  if (is.null(body) || !is.list(body)) {
    return(list(status = "failed", message = "empty response"))
  }
  rl <- if (is.list(body$rate_limit)) body$rate_limit else body
  num <- function(x) {
    if (is.null(x) || !length(x)) return(NA_real_)
    v <- suppressWarnings(as.numeric(x[[1]]))
    if (length(v) == 1) v else NA_real_
  }
  costs <- rl$endpoint_costs_usd %||% list()
  list(
    status = "ok",
    message = NA_character_,
    daily_budget = num(rl$daily_budget_usd),
    daily_remaining = num(rl$daily_remaining_usd),
    prepaid_remaining = num(rl$prepaid_remaining_usd),
    resets_in = num(rl$resets_in_seconds),
    search_cost = num(costs$search),
    singleton_cost = num(costs$singleton)
  )
}


openalex_normalise <- function(w) {
  authors <- vapply(
    w$authorships %||% list(),
    function(a) json_first(a$author$display_name),
    character(1)
  )
  source <- w$primary_location$source
  first_page <- json_first(w$biblio$first_page)
  last_page <- json_first(w$biblio$last_page)
  pages <- if (!is.na(first_page) && !is.na(last_page)) {
    paste0(first_page, "-", last_page)
  } else if (!is.na(first_page)) {
    first_page
  } else if (!is.na(last_page)) {
    # pages_to_tags() reads a leading dash as "end page only"
    paste0("-", last_page)
  } else {
    NA_character_
  }
  ids <- w$ids
  ext <- c(
    openalex = sub(".*/", "", json_first(ids$openalex)),
    pmid = sub(".*/", "", json_first(ids$pmid)),
    pmcid = sub(".*/", "", json_first(ids$pmcid))
  )
  ext <- ext[!is.na(ext)]
  title <- json_first(w$display_name)
  if (is.na(title)) {
    title <- json_first(w$title)
  }
  new_candidate(
    "openalex",
    doi = clean_doi(json_first(w$doi)),
    title = title,
    authors = display_names_to_ris(authors),
    year = json_int(w$publication_year),
    abstract = oa_abstract(w$abstract_inverted_index),
    journal = json_first(source$display_name),
    volume = json_first(w$biblio$volume),
    issue = json_first(w$biblio$issue),
    pages = pages,
    publisher = json_first(source$host_organization_name),
    language = json_first(w$language),
    external_ids = ext
  )
}


# ----------------------------------------------------------------------------
#  Semantic Scholar  (https://api.semanticscholar.org/graph/v1)
#
#  An API key goes in the x-api-key header and buys 1 request/s of your own.
#  Without one, every anonymous caller shares one pool, which answers 429
#  often; the retry/backoff handles some of that, the rest is reported as
#  failures. Throttled to 1 request/s either way.
# ----------------------------------------------------------------------------

s2_fields <- function() {
  "title,abstract,year,authors,externalIds,venue,publicationVenue,journal"
}


s2_lookup <- function(query, cfg) {
  headers <- if (nzchar(cfg$s2_api_key)) {
    list(`x-api-key` = cfg$s2_api_key)
  } else {
    list()
  }
  base <- "https://api.semanticscholar.org/graph/v1"
  doi <- clean_doi(query$doi)
  if (!is.na(doi)) {
    body <- enrich_http_get(
      paste0(base, "/paper/DOI:", utils::URLencode(doi, reserved = TRUE)),
      query = list(fields = s2_fields()),
      headers = headers,
      cfg = cfg,
      realm = "semantic-scholar",
      rate = 1
    )
    if (is.null(body) || !is.list(body)) {
      return(NULL)
    }
    return(s2_normalise(body))
  }
  if (is.null(query$title) || is.na(query$title)) {
    return(list())
  }
  # Semantic Scholar's search documentation: hyphenated terms match nothing,
  # so hyphens are replaced with spaces
  q_title <- trimws(gsub("[[:space:]]+", " ", gsub("-", " ", query$title)))
  body <- enrich_http_get(
    paste0(base, "/paper/search"),
    query = list(query = q_title, limit = cfg$search_rows, fields = s2_fields()),
    headers = headers,
    cfg = cfg,
    realm = "semantic-scholar",
    rate = 1
  )
  data <- body$data
  if (is.null(data)) {
    return(list())
  }
  lapply(Filter(is.list, data), s2_normalise)
}


s2_normalise <- function(p) {
  authors <- vapply(
    p$authors %||% list(),
    function(a) json_first(a$name),
    character(1)
  )
  journal <- json_first(p$journal$name)
  if (is.na(journal)) {
    journal <- json_first(p$venue)
  }
  ext_src <- p$externalIds %||% list()
  ext <- c(
    pmid = json_first(ext_src$PubMed),
    pmcid = json_first(ext_src$PubMedCentral),
    arxiv = json_first(ext_src$ArXiv),
    dblp = json_first(ext_src$DBLP),
    s2 = json_first(ext_src$CorpusId)
  )
  ext <- ext[!is.na(ext)]
  new_candidate(
    "semantic_scholar",
    doi = clean_doi(json_first(ext_src$DOI)),
    title = json_first(p$title),
    authors = display_names_to_ris(authors),
    year = json_int(p$year),
    abstract = json_first(p$abstract),
    journal = journal,
    volume = json_first(p$journal$volume),
    pages = json_first(p$journal$pages),
    external_ids = ext
  )
}


`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}
