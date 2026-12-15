#' Verify stored Norse Feedback scale scores against item responses
#'
#' Compare stored raw scale scores with the package's scoring rules under two
#' hypotheses: the items retain original agreement coding, or the problem
#' items are already coded higher = worse. The input data are left untouched.
#'
#' @param dat A data frame with numeric item responses (short names such as
#'   `Q100`) and stored numeric scale scores (such as `sad` and `intMem`).
#' @param scales Character vector of stored scale columns to check. By default,
#'   check all recognized raw score columns present in `dat`.
#' @param version NF version label, once or per row. Accepts the aliases used
#'   by [score_all()]. With `NULL`, use `version_variable` if present and
#'   otherwise use NF3. Supply `version = "2"` for NF2 data without a version
#'   column. Rows with missing or unrecognized labels in `version_variable`
#'   cannot be checked.
#' @param version_variable Name of the version column used when `version` is
#'   `NULL`. Defaults to `"Ver_10"`.
#' @param tolerance Maximum absolute difference counted as a match. Defaults
#'   to `1e-8`. For example, use `0.005 + 1e-8` for scores rounded to two
#'   decimal places.
#'
#' @details
#' The audit checks standard raw scores from [score_all()], [score_all_nf3()],
#' and [score_all_NORSE2()], using [prepare_nf_items()] for direction and
#' special codes. Expected scores use the available responses, as in the
#' scorers. If some item columns are absent, a match verifies the score using
#' the supplied columns, and a discrepancy may reflect omitted responses.
#' The audit reports missing item columns. Over/under, normed, and factor
#' scores are outside the scope of these scoring rules.
#'
#' A missing stored score and a missing expected score provide no evidence.
#' A missing stored score with an expected value, or a stored value where the
#' scoring rules produce a missing score, is a discrepancy. When none of an
#' applicable scale's item columns are present, stored values are unchecked.
#'
#' Coding is inferred from which hypothesis reproduces the stored scores.
#' The inference assumes the scores were intended to follow the package's
#' scoring rules. For an independent check of NF3 item direction, see
#' [audit_nf_reverse()].
#'
#' @return A list with the following components.
#' \describe{
#'   \item{status}{`"correct"` if one or both conventions reproduce every
#'     compared score, `"mixed"` if every compared row can be reproduced but
#'     different rows require different conventions, `"incorrect"` if any
#'     compared row cannot be reproduced under either convention, or
#'     `"unverifiable"` if there are no comparisons or stored values remain
#'     unchecked and no row was found incorrect.}
#'   \item{input_coding}{`"agreement"` or `"higher_is_worse"` if a correct
#'     result uniquely supports that convention, otherwise `NA_character_`.
#'     Both conventions can agree for scales without reversed items or for
#'     responses that yield the same score either way.}
#'   \item{scales}{A data frame with the same verdict and coding fields per
#'     scale, counts of compared rows, matches under each convention, and
#'     unchecked stored values, and a `missing_items` list column with absent
#'     item column names for the applicable versions.}
#'   \item{mismatches}{A data frame with input row numbers, scale names, stored
#'     values, and both expected scores. It shows the comparisons that rule
#'     out either convention on rows that neither convention can reproduce.}
#' }
#' @seealso [audit_nf_reverse()], [prepare_nf_items()], [score_all()]
#' @examples
#' dat <- data.frame(Q100 = c(2, 5), sad = c(2, 5),
#'                   Q223 = c(7, 5), impulsivity = c(1, 3))
#' result <- audit_nf_scores(dat)
#' result$input_coding
#' result$scales
#' @export
audit_nf_scores <- function(dat, scales = NULL, version = NULL,
                            version_variable = "Ver_10", tolerance = 1e-8) {
  if (!is.data.frame(dat) || anyDuplicated(names(dat))) {
    stop("dat must be a data frame with unique column names.", call. = FALSE)
  }
  if (!is.numeric(tolerance) || length(tolerance) != 1L ||
      !is.finite(tolerance) || tolerance < 0) {
    stop("tolerance must be a finite nonnegative number.", call. = FALSE)
  }
  if (is.null(version)) {
    if (!is.character(version_variable) || length(version_variable) != 1L ||
        is.na(version_variable) || !nzchar(version_variable)) {
      stop("version_variable must be a single column name.", call. = FALSE)
    }
    version <- if (version_variable %in% names(dat)) dat[[version_variable]] else "3"
  } else {
    if ((!is.character(version) && !is.numeric(version)) ||
        !length(version) %in% c(1L, nrow(dat))) {
      stop("version must be supplied once or per row.", call. = FALSE)
    }
    if (any(!is.na(version))) normalize_nf_versions(version[!is.na(version)])
  }
  version <- normalize_nf_version_values(rep(version, length.out = nrow(dat)))
  rows_by_version <- split(seq_len(nrow(dat)), version)

  item_keys <- list("2" = nf_score_audit_items("2"), "3" = nf_score_audit_items("3"))
  known_scales <- intersect(names(dat), union(names(item_keys[["2"]]), names(item_keys[["3"]])))
  if (is.null(scales)) scales <- known_scales
  if (!is.character(scales) || anyNA(scales) || anyDuplicated(scales) ||
      !all(scales %in% known_scales)) {
    stop("scales must contain unique, recognized NF raw score columns in dat.", call. = FALSE)
  }
  if (!length(scales)) stop("No NF raw score columns selected.", call. = FALSE)
  for (scale in scales) {
    x <- dat[[scale]]
    if (!is.null(dim(x)) || !(is.numeric(x) || (is.logical(x) && all(is.na(x))))) {
      stop("Stored scores in ", scale, " must be numeric.", call. = FALSE)
    }
  }

  items <- unique(unlist(lapply(item_keys, function(key) key[intersect(scales, names(key))]),
                         use.names = FALSE))
  responses <- as.data.frame(dat)[intersect(items, names(dat))]
  for (item in names(responses)) {
    x <- responses[[item]]
    if (is.logical(x) && is.null(dim(x)) && all(is.na(x))) responses[[item]] <- as.numeric(x)
  }
  codings <- c("agreement", "higher_is_worse")
  prepared <- lapply(codings, function(coding) {
    if (!nrow(dat)) return(responses)
    suppressMessages(prepare_nf_items(responses, coding, version))
  })

  comparisons <- lapply(scales, function(scale) {
    stored <- as.numeric(dat[[scale]])
    expected <- matrix(NA_real_, nrow(dat), length(codings), dimnames = list(NULL, codings))
    checkable <- !is.na(version)
    missing_items <- character()
    for (ver in names(rows_by_version)) {
      rows <- rows_by_version[[ver]]
      keys <- item_keys[[ver]][[scale]]
      if (!length(keys)) next
      missing_items <- union(missing_items, setdiff(keys, names(responses)))
      available <- intersect(keys, names(responses))
      if (!length(available)) {
        checkable[rows] <- FALSE
        next
      }
      for (candidate in seq_along(codings)) {
        values <- prepared[[candidate]][rows, available, drop = FALSE]
        expected[rows, candidate] <- if (identical(available, "Q226")) {
          values[["Q226"]]
        } else {
          score_NORSE_mean(values)
        }
      }
    }

    compared <- checkable & (!is.na(stored) | rowSums(!is.na(expected)) > 0L)
    unchecked <- !checkable & !is.na(stored)
    same <- function(candidate) {
      (!compared) | (is.na(stored) & is.na(candidate)) |
        (!is.na(stored) & !is.na(candidate) & abs(stored - candidate) <= tolerance)
    }
    agreement <- same(expected[, "agreement"])
    higher <- same(expected[, "higher_is_worse"])
    verdict <- nf_score_audit_verdict(agreement, higher, compared, unchecked)
    summary <- data.frame(scale = scale, status = verdict$status,
                          input_coding = verdict$input_coding, n_compared = sum(compared),
                          n_agreement = sum(compared & agreement),
                          n_higher_is_worse = sum(compared & higher),
                          n_unchecked = sum(unchecked), missing_items = I(list(missing_items)))
    list(summary = summary, compared = compared, unchecked = unchecked,
         agreement = agreement, higher = higher, stored = stored, expected = expected)
  })

  agreement <- Reduce(`&`, lapply(comparisons, `[[`, "agreement"))
  higher <- Reduce(`&`, lapply(comparisons, `[[`, "higher"))
  compared <- Reduce(`|`, lapply(comparisons, `[[`, "compared"))
  unchecked <- Reduce(`|`, lapply(comparisons, `[[`, "unchecked"))
  verdict <- nf_score_audit_verdict(agreement, higher, compared, unchecked)
  mismatches <- lapply(comparisons, function(x) {
    rows <- which(!agreement & !higher & (!x$agreement | !x$higher))
    data.frame(row = rows, scale = rep(x$summary$scale, length(rows)),
               stored = x$stored[rows], agreement = x$expected[rows, "agreement"],
               higher_is_worse = x$expected[rows, "higher_is_worse"])
  })
  c(verdict, list(scales = do.call(rbind, lapply(comparisons, `[[`, "summary")),
                  mismatches = do.call(rbind, mismatches)))
}

nf_score_audit_items <- function(version) {
  nf2 <- version == "2"
  scales <- if (nf2) c(scale_names, "alliance", "needs") else scale_names_nf3
  suffix <- if (nf2) ".names" else ".names.nf3"
  keys <- mget(paste0(scales, suffix), envir = environment(nf_score_audit_items), inherits = TRUE)
  names(keys) <- scales
  if (nf2) {
    # score_all() uses these NF3 column names for the corresponding NF2 scales.
    keys[c("intAvoid", "physAnx", "socAvoid", "pref")] <-
      keys[c("internal", "somAnx", "avoidSoc", "needs")]
  }
  keys$QOL <- "Q226"
  metadata <- if (nf2) nf2.1.item.descriptions else NF3.1_items
  active_items <- union(metadata$item, nf_scoring_exceptions(version))
  lapply(keys, intersect, active_items)
}

nf_score_audit_verdict <- function(agreement, higher, compared, unchecked) {
  fits <- c(agreement = all(agreement), higher_is_worse = all(higher))
  status <- if (any(!agreement & !higher)) {
    "incorrect"
  } else if (!any(compared) || any(unchecked)) {
    "unverifiable"
  } else if (!any(fits)) {
    "mixed"
  } else {
    "correct"
  }
  input_coding <- if (status == "correct" && sum(fits) == 1L) names(fits)[fits] else NA_character_
  list(status = status, input_coding = input_coding)
}
