# ============================================================================
#  Title matching: parity with rapidfuzz, and the subset guard
#
#  fixtures/title_match_fixture_v2.json was generated in sr-platform by
#  make_title_match_fixture_v2.py with rapidfuzz 3.14.5. a = the record's own
#  title, b = the provider's. Scores must agree to 0.005; decisions exactly.
#  A decision that differs only where a score is within 0.005 of a threshold
#  is a rounding question to report, not a reason to move the threshold.
# ============================================================================

title_fixture <- function() {
  jsonlite::fromJSON(
    testthat::test_path("fixtures", "title_match_fixture_v2.json"),
    simplifyVector = FALSE
  )
}

# JSON null -> NA, as the record's title would be
fx_title <- function(x) if (is.null(x)) NA_character_ else x

# sr-platform's decisions: token set only
legacy_title_search <- function(a, b) title_token_set(a, b) >= 0.90
legacy_doi_correction <- function(a, b) title_token_set(a, b) >= 0.97


test_that("the fixture is complete", {
  fx <- title_fixture()
  expect_length(fx$cases, 179)
  expect_equal(fx$parameters$title_match, match_control()$title_match)
  expect_equal(fx$parameters$doi_correct, match_control()$doi_correct)
  expect_equal(fx$parameters$sort_min, match_control()$sort_min)
  expect_equal(fx$parameters$min_title_tokens, match_control()$min_title_tokens)
})

test_that("the notice pattern is the fixture's", {
  expect_identical(title_notice_regex(), title_fixture()$notice_regex)
})

test_that("token_set and token_sort agree with rapidfuzz", {
  fx <- title_fixture()
  tol <- fx$tolerance_suggested
  for (cs in fx$cases) {
    a <- fx_title(cs$a)
    b <- fx_title(cs$b)
    expect_equal(title_token_set(a, b), cs$token_set, tolerance = tol,
                 info = paste("token_set:", cs$id))
    expect_equal(title_token_sort(a, b), cs$token_sort, tolerance = tol,
                 info = paste("token_sort:", cs$id))
    expect_equal(title_n_tokens(a), cs$a_n_tokens,
                 info = paste("n_tokens:", cs$id))
  }
})

test_that("notices are flagged exactly as in the fixture", {
  for (cs in title_fixture()$cases) {
    expect_identical(title_is_notice(fx_title(cs$a)), cs$a_is_notice,
                     info = paste("a:", cs$id))
    expect_identical(title_is_notice(fx_title(cs$b)), cs$b_is_notice,
                     info = paste("b:", cs$id))
  }
})

test_that("decisions under the default match_control() match the fixture", {
  m <- match_control()
  for (cs in title_fixture()$cases) {
    a <- fx_title(cs$a)
    b <- fx_title(cs$b)
    expect_identical(accept_doi_verify(a, b, m), cs$accept_doi_verify,
                     info = paste("doi_verify:", cs$id))
    expect_identical(accept_title_search(a, b, m), cs$accept_title_search,
                     info = paste("title_search:", cs$id))
    expect_identical(accept_doi_correction(a, b, m), cs$accept_doi_correction,
                     info = paste("doi_correction:", cs$id))
  }
})

test_that("legacy settings reproduce sr-platform's decisions", {
  legacy <- match_control(sort_min = 0, min_title_tokens = 0,
                          reject_notices = FALSE)
  for (cs in title_fixture()$cases) {
    a <- fx_title(cs$a)
    b <- fx_title(cs$b)
    expect_identical(legacy_title_search(a, b), cs$legacy_accept_title_search,
                     info = paste("legacy helper search:", cs$id))
    expect_identical(legacy_doi_correction(a, b),
                     cs$legacy_accept_doi_correction,
                     info = paste("legacy helper correction:", cs$id))
    # the guard switched off gives the same title-search decision
    expect_identical(accept_title_search(a, b, legacy),
                     cs$legacy_accept_title_search,
                     info = paste("legacy match_control:", cs$id))
  }
})

test_that("accented and eszett titles are lower-cased as Unicode", {
  # these depend on tolower() handling UTF-8, which it does even under the
  # C locale read_ris() sets while reading
  expect_equal(title_token_set("ÉVALUATION D'IMPACT", "évaluation d'impact"), 1)
  expect_equal(title_token_sort("ÉVALUATION D'IMPACT", "évaluation d'impact"), 1)
  expect_equal(title_token_set("Straßenbau und Armut", "STRASSENBAU UND ARMUT"),
               0.926829, tolerance = 0.005)
  old <- Sys.getlocale("LC_CTYPE")
  on.exit(Sys.setlocale("LC_CTYPE", old), add = TRUE)
  suppressWarnings(Sys.setlocale("LC_CTYPE", "C"))
  expect_equal(title_token_set("ÉVALUATION D'IMPACT", "évaluation d'impact"), 1)
})

test_that("token order uses code points, not the locale", {
  # sort() would put "a" before "B" in most locales; radix puts "B" first,
  # which is what rapidfuzz (Python's sorted()) does on lower-cased text too
  expect_equal(title_token_sort("b a", "a b"), 1)
  expect_equal(title_token_sort("zebra Ärger apple", "apple zebra ärger"), 1)
})

test_that("rejection reasons name the guard that fired", {
  expect_match(
    title_rejection_reason("Malaria", "Malaria control in Africa"),
    "too short"
  )
  expect_match(
    title_rejection_reason(
      "Cash transfers and child health in Kenya",
      "Erratum: Cash transfers and child health in Kenya"
    ),
    "erratum"
  )
  expect_match(
    title_rejection_reason(
      "Microfinance and women's empowerment in Bangladesh",
      "Microfinance and women's"
    ),
    "subset or superset"
  )
  expect_true(is.na(title_rejection_reason(
    "Microfinance in Bangladesh", "Microfinance in Bangladesh"
  )))
})

test_that("match_control() validates its arguments", {
  expect_error(match_control(title_match = 1.5), "between 0 and 1")
  expect_error(match_control(min_title_tokens = -1), "non-negative")
  expect_error(match_control(reject_notices = NA), "TRUE or FALSE")
  expect_s3_class(match_control(), "ristools_match_control")
  expect_output(print(match_control()), "sort_min")
})
