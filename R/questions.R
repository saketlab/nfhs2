# Full questionnaire question bank, bundled in inst/extdata/nfhs2_questions.csv
# and parsed from the official IIPS NFHS-2 questionnaire instruments. Cached on
# first use.
.nfhs2_questions_cache <- new.env(parent = emptyenv())

.nfhs2_load_questions <- function() {
  if (is.null(.nfhs2_questions_cache$data)) {
    path <- system.file("extdata", "nfhs2_questions.csv", package = "nfhs2")
    if (!nzchar(path) || !file.exists(path)) {
      cli::cli_abort(c(
        "x" = "Bundled question bank {.file nfhs2_questions.csv} not found.",
        "i" = "Reinstall the package, or rebuild it from source."
      ))
    }
    df <- utils::read.csv(path, stringsAsFactors = FALSE, colClasses = "character")
    df$page <- as.integer(df$page)
    df$n_options <- as.integer(df$n_options)
    .nfhs2_questions_cache$data <- tibble::as_tibble(df)
  }
  .nfhs2_questions_cache$data
}


#' Full questionnaire wording for NFHS-2
#'
#' Returns the verbatim survey questions (and their response options) from the
#' official NFHS-2 questionnaire instruments. This complements the recode
#' variable labels from [nfhs2_var_label()] / [nfhs2_search_vars()], which are
#' abbreviated descriptions (Stata caps variable labels at 80 characters) rather
#' than the full question text.
#'
#' Each row is one question: the questionnaire `form` it came from, the
#' questionnaire `question_no`, the full `question_text`, the coded
#' `response_options` (`"label=code; ..."`), and the `skip_to` target.
#'
#' @section Mapping to recode variables:
#' Questionnaire question numbers are **not** a 1:1 key to DHS recode variable
#' codes (e.g. `v106`, `b4`), and no reliable automatic crosswalk exists. Use
#' `search` to find the wording behind a topic (e.g. `nfhs2_questions("anaemia")`,
#' `nfhs2_questions("highest grade")`) and read it alongside the variable labels.
#'
#' @section Source & caveats:
#' Parsed from the IIPS NFHS-2 (1998-99) Household and Woman's questionnaire
#' instruments. `question_text` is populated for every row; coded
#' `response_options` only where the form provides them (open-ended, numeric,
#' and CHECK/instruction items have none).
#'
#' @param search Optional keyword to filter on. Matched (case-insensitively)
#'   against the question text and response options. See `regex`.
#' @param form Optional questionnaire form to restrict to, e.g. `"household"` or
#'   `"woman"`. See [nfhs2_question_forms()].
#' @param regex If `FALSE` (default) `search` is a fixed substring; if `TRUE` it
#'   is treated as a regular expression.
#'
#' @return A tibble with columns `questionnaire`, `page`, `question_no`,
#'   `question_text`, `response_options`, `n_options`, `skip_to`.
#' @export
#'
#' @examples
#' # All questions in the woman's questionnaire
#' \dontrun{
#' nfhs2_questions(form = "woman")
#'
#' # Find the full wording behind a topic
#' nfhs2_questions("marriage")
#' nfhs2_questions("source of drinking water", form = "household")
#' }
nfhs2_questions <- function(search = NULL, form = NULL, regex = FALSE) {
  q <- .nfhs2_load_questions()

  if (!is.null(form)) {
    forms <- unique(q$questionnaire)
    bad <- setdiff(tolower(form), forms)
    if (length(bad) > 0) {
      cli::cli_abort(c(
        "x" = "Unknown questionnaire form{?s}: {.val {bad}}.",
        "i" = "Available: {.val {forms}}"
      ))
    }
    q <- q[q$questionnaire %in% tolower(form), , drop = FALSE]
  }

  if (!is.null(search) && nzchar(search)) {
    hay <- paste(q$question_text, q$response_options)
    keep <- if (regex) {
      grepl(search, hay, ignore.case = TRUE)
    } else {
      grepl(tolower(search), tolower(hay), fixed = TRUE)
    }
    q <- q[keep, , drop = FALSE]
  }

  tibble::as_tibble(q)
}


#' Questionnaire forms available for NFHS-2
#'
#' @return Character vector of questionnaire form names in the bundled
#'   NFHS-2 question bank (e.g. `"household"`, `"woman"`).
#' @export
#'
#' @examples
#' nfhs2_question_forms()
nfhs2_question_forms <- function() {
  sort(unique(.nfhs2_load_questions()$questionnaire))
}
