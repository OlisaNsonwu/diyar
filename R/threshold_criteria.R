#' @name threshold_criteria
#' @aliases threshold_criteria
#' @title Record linkage match thresholds
#'
#' @description Set thresholds for record matches in \code{\link{links_wf_probabilistic}} and \code{\link{links_af_probabilistic}}.
#' @param absolute_score \code{[numeric|number_line]}. A linkage score, or range of linkage scores, to accept as match. The accepted range is \code{0 -> Inf}.
#' @param relative_to_pair \code{[numeric|number_line]}. A relative threshold based on the attainable score range of record-pair being evaluated. The accepted range is \code{0 -> 1}.
#' @param relative_to_dataset \code{[numeric|number_line]}. A relative threshold based on the attainable score range within the dataset. The accepted range is \code{0 -> 1}.
#' @param threshold_criteria \code{[sub_criteria]}. A nested \code{threshold_criteria()}.
#' @seealso
#' \code{\link{links_wf_probabilistic}}; \code{\link{links_af_probabilistic}}; \code{\link{sub_criteria}};
#' @return \code{\link{sub_criteria}}
#'
#' @details
#' \bold{\code{threshold_criteria()}} defines linkage score thresholds for \code{\link{links_wf_probabilistic}} and \code{\link{links_af_probabilistic}}.
#' Record pairs with scores satisfying these thresholds are considered matches.
#' Thresholds can be combined and nested using \code{operator = "and"} or \code{operator = "or"}.
#'
#' @examples
#' data("patient_records")
#' criteria_2 <-
#'   as.list(patient_records[c("forename", "middlename", "dateofbirth")])
#'
#' # Record-pairs with a score of >=2 are taken as matches
#' pids_2a <- links_af_probabilistic(
#'   attribute = criteria_2,
#'   blocking_attribute = patient_records$surname,
#'   score_threshold = threshold_criteria(absolute_score = 2),
#'   probabilistic = FALSE)
#'
#' # When `probabilistic = FALSE`,
#' # the above is the same as 2/3 of attainable range of scores for a record pair
#' pids_2b <- links_af_probabilistic(
#'   attribute = criteria_2, blocking_attribute = patient_records$surname,
#'   score_threshold = threshold_criteria(relative_to_pair = 2/3),
#'   probabilistic = FALSE)
#'
#' # Same results
#' all(pids_2a$pid, pids_2b$pid)
#'
#' # Mid point of the range of attainable scores in the dataset
#' pids_2c <- links_af_probabilistic(
#'   attribute = criteria_2, blocking_attribute = patient_records$surname,
#'   score_threshold = threshold_criteria(relative_to_dataset = .5),
#'   probabilistic = TRUE)
#'
#' # Mid point of the range of attainable scores in the dataset OR
#' # Mid point of the range of attainable scores for the record-pair
#' pids_2d <- links_af_probabilistic(
#'   attribute = criteria_2, blocking_attribute = patient_records$surname,
#'   score_threshold = threshold_criteria(
#'     relative_to_dataset = .5, relative_to_pair = .5, operator = 'or'),
#'   probabilistic = TRUE)
#'
#' # The mid-score AND (
#' #  Mid point of the range of attainable scores in the dataset OR
#' #  Mid point of the range of attainable scores for the record-pair
#' #  )
#'
#' pids_2e <- links_af_probabilistic(
#'   attribute = criteria_2,
#'   blocking_attribute = patient_records$surname,
#'   score_threshold = threshold_criteria(
#'     threshold_criteria = threshold_criteria(
#'       relative_to_dataset = .5, relative_to_pair = .5, operator = 'or'),
#'     absolute_score = prob_score_range(criteria_2)$mid_score,
#'     operator = 'and'), probabilistic = TRUE)
#'
#'
#' table(pids_2c$pid@pid_total > 1)
#' # More matches compared to `pids_2c` due to the less restrictive threshold
#' table(pids_2d$pid@pid_total > 1)
#' # Less matches compared to `pids_2d` due to the more restrictive threshold
#' table(pids_2e$pid@pid_total > 1)
#'
#' @export
threshold_criteria <- function(
    absolute_score = NULL,
    relative_to_pair = NULL,
    relative_to_dataset = NULL,
    threshold_criteria = NULL,
    operator = 'or'){

  thresholds <-
    list(
      'absolute_score' = absolute_score,
      'relative_to_pair' = relative_to_pair,
      'relative_to_dataset' = relative_to_dataset,
      'threshold_criteria' = threshold_criteria)

  lens <- unlist(lapply(thresholds, length), use.names = FALSE)
  null.lgk <- lens == 0
  thresholds <- thresholds[!null.lgk]

  err <- err_threshold_criteria(thresholds)
  if(!isFALSE(err)) stop(err, call. = FALSE)

  for(i in seq_len(length(thresholds))){
    i.tnm <- names(thresholds[i])
    if(grepl('^threshold_criteria', i.tnm)) next

    rng_z <- ifelse(grepl('^relative', i.tnm),1,Inf)
    if(!inherits(thresholds[[i]], 'number_line')){
      thresholds[[i]] <- number_line(thresholds[[i]], rng_z)
    }
  }

  funcs <- list(
    absolute_score = cmp_absolute_score, relative_to_pair = cmp_relative_to_pair,
    relative_to_dataset = cmp_relative_to_dataset, threshold_criteria = exact_match)
  thresholds_nm <- names(thresholds)
  funcs <- funcs[match(thresholds_nm, names(funcs))]
  names(thresholds) <- NULL
  names(funcs) <- thresholds_nm

  prep_func <- function(...) sub_criteria(..., match_funcs = funcs, operator = operator)
  x <- do.call(prep_func, thresholds)
  x
}

