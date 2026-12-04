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
  req <- httr2::req_user_agent(req, enrich_user_agent(cfg$email))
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
    is_transient = function(resp) {
      httr2::resp_status(resp) %in% c(429L, 500L, 502L, 503L, 504L)
    },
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
    stop(
      "HTTP ", status, " from ", url,
      if (nzchar(detail)) paste0(": ", gsub("[[:space:]]+", " ", detail)),
      call. = FALSE
    )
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
      rate = if (polite) 10 else 5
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
    rate = if (polite) 3 else 1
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
#  Without a key there is a small daily allowance for testing; past it requests
#  fail, and ris_enrich() reports them as failures. Usage beyond a free key's
#  daily allowance is billed to the key's owner. 10 requests/s without a key,
#  more with one; 5/s is used here.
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
    body <- enrich_http_get(
      "https://api.openalex.org/works",
      query = c(
        list(filter = paste0("doi:", doi), `per-page` = 1,
             select = openalex_select()),
        key
      ),
      cfg = cfg,
      realm = "openalex",
      rate = 5
    )
    res <- body$results
    if (is.null(res) || !length(res)) {
      return(NULL)
    }
    return(openalex_normalise(res[[1]]))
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
