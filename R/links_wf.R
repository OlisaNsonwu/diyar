#' @name link_wf
#' @title Record linkage
#'
#' @description Deterministic and probabilistic record linkage.
#' Assign unique identifiers to records based on partial, nested or calculated probabilities.
#'
#' @param attribute \code{[atomic|list|data.frame|matrix|d_attribute]}. Attributes to compare.
#' @param cmp_func \code{[list|function]}. String comparators for each \code{attribute}. See \code{Details}.
#' @param attr_threshold \code{[list|numeric|\link{number_line}|\link[=threshold_criteria]{sub_criteria}]}. Weight-thresholds for each \code{cmp_func}. See \code{Details}.
#' @param probabilistic \code{[logical]}. If \code{TRUE}, scores are assigned base on the Fellegi-Sunter model for probabilistic record linkage. See \code{Details}.
#' @param m_probability \code{[list|numeric]}. The probability that a matching records are the same entity.
#' @param u_probability \code{[list|numeric]}. The probability that a matching records are not the same entity.
#' @param score_threshold \code{[numeric|\link{number_line}|\link[=threshold_criteria]{sub_criteria}]}. Score-threshold for linked records. See \code{Details}.
#' @param id_1 \code{[list|numeric]}. Record id or index of one half of a record-pair.
#' @param id_2 \code{[list|numeric]}. Record id or index of one half of a record-pair.
#' @param ... Arguments passed to \bold{\code{links}}
#' @param blocking_attribute \code{[atomic]}. Passed to \bold{\code{criteria}} in \bold{\code{\link{links}}}.
#' @param repeats_allowed \code{[logical]} Passed to \bold{\code{repeats_allowed}} in \bold{\code{\link{links}}}.
#' @param permutations_allowed \code{[logical]} Passed to \bold{\code{permutations_allowed}} in \bold{\code{\link{links}}}.
#' @param ignore_same_source \code{[logical]} Passed to \bold{\code{ignore_same_source}} in \bold{\code{\link{links}}}.
#' @param data_source \code{[character]}. Passed to \bold{\code{data_source}} in \bold{\code{\link{links}}}.
#' @param display \code{[character]}. Passed to \bold{\code{display}} in \bold{\code{\link{links}}}.
#' @param return_weights If \code{TRUE}, returns the match-weights and score-thresholds for record pairs.
#' @param missing_proxies \code{[atomic]} Values to be treated as missing data.
#' @return \code{\link[=pid-class]{pid}}; \code{list}
#'
#' @seealso \code{\link{links}}
#'
#' @details
#' \bold{\code{links_wf_probabilistic()}} - A wrapper function of
#' \code{\link{links}} with a specific \code{\link{sub_criteria}} and to
#' achieve probabilistic record linkage
#'
#' \bold{\code{links_af_probabilistic()}} - A quicker non-batched alternative
#' but with increased memory usage.
#'
#' \code{links_af_probabilistic()} and \code{links_wf_probabilistic()} require
#' a linkage score threshold. prob_score_range() can be used to explore
#' attainable score ranges and define thresholds using
#' \code{\link{threshold_criteria}}. However, relative thresholds based on the
#' attainable scores from the dataset as a whole or for each record pair can
#' also be specified by providing values between \code{0} and \code{1}. See
#' \code{help(threshold_criteria)} for further details.
#'
#' To supporting existing code, numeric or number_line objects passed to
#' \code{score_threshold} are treated as \code{absolue_scores}.
#'
#' Additionally, post linkage, a custom selection of record-pairs can be
#' selected as matches and passed to \code{make_pids_from_weights()} to recreate
#' a new group identifier (\code{pid} object).
#'
#' @references
#' Fellegi, I. P., & Sunter, A. B. (1969). A Theory for Record Linkage.
#'  \emph{Journal of the Statistical Association}, 64(328), 1183 - 1210. https://doi.org/10.1080/01621459.1969.10501049
#'
#' Asher, J., Resnick, D., Brite, J., Brackbill, R., & Cone, J. (2020). An Introduction to Probabilistic Record Linkage with a Focus on Linkage Processing for WTC Registries. \emph{International journal of environmental research and public health}, 17(18), 6937. https://doi.org/10.3390/ijerph17186937.
#'
#' See \code{vignette("links")} for more information.
#' @aliases links_wf
#'
#' @examples
#' data(patient_records)
#'
#' criteria_1 <- as.list(patient_records[c("forename", "middlename", "dateofbirth")])
#' block_attr <- patient_records$surname
#'
#' # Non-probabilistic comparison of forename, middlename and date of birth
#' pd1a <- links_af_probabilistic(
#'   attribute = criteria_1, cmp_func = exact_match,
#'   probabilistic = FALSE, blocking_attribute = block_attr,
#'   attr_threshold = threshold_criteria(absolute_score = 2))
#'
#' # The same threshold expressed relative to the rage of
#' attainable scores for the dataset
#' pd1b <- links_af_probabilistic(
#'   attribute = criteria_1, cmp_func = exact_match,
#'   probabilistic = FALSE, blocking_attribute = block_attr,
#'   attr_threshold = threshold_criteria(relative_to_dataset = 2/3))
#'
#' age_diff <- function(x, y){
#'   diff <- abs(as.numeric(x) - as.numeric(y))
#'   wgt <-  diff %in% 0:(365 * 10) & !is.na(diff)
#'   wgt
#' }
#'
#' # Attainable probabilistic linkage scores when m-probability is 0.95
#' prob_scores <- prob_score_range(
#'   attribute = criteria_1, m_probability = 0.95, u_probability = NULL)
#'
#' pd1c <- links_af_probabilistic(
#'   attribute = criteria_1, cmp_func = c(exact_match, exact_match, age_diff),
#'   probabilistic = TRUE, blocking_attribute = block_attr, m_probability = 0.95,
#'   score_threshold = threshold_criteria(absolute_score = prob_scores$mid_score))
#'
#' # An example of a combined (`OR`) threshold
#' pd1d <- links_af_probabilistic(
#'   attribute = criteria_1, cmp_func = c(exact_match, exact_match, age_diff),
#'   probabilistic = TRUE, blocking_attribute = block_attr, m_probability = 0.95,
#'   score_threshold = threshold_criteria(
#'     absolute_score = prob_scores$mid_score, relative_to_pair = .8,
#'     operator = 'or'))
#'
#' # Equivalent with `links_wf_probabilistic`
#' pd1e <- links_wf_probabilistic(
#'   attribute = criteria_1, cmp_func = c(exact_match, exact_match, age_diff),
#'   probabilistic = TRUE, blocking_attribute = block_attr, m_probability = 0.95,
#'   score_threshold = threshold_criteria(
#'     absolute_score = prob_scores$mid_score, relative_to_pair = .8,
#'     operator = 'or'), check_duplicates = TRUE, recursive = TRUE)
#'
#' # New `pid` objects reconstructed from a custom subset of record pairs
#' pd1f <- links_wf_probabilistic(
#'   attribute = criteria_1, cmp_func = c(exact_match, exact_match, age_diff),
#'   probabilistic = TRUE, blocking_attribute = block_attr, m_probability = 0.95,
#'   score_threshold = threshold_criteria(
#'     absolute_score = prob_scores$mid_score, relative_to_pair = .8,
#'     operator = 'or'), check_duplicates = TRUE, recursive = TRUE,
#'   return_weights = TRUE)
#'
#' head(pd1f$pid_weights, 10)
#' # Only the first record pair
#' pd1g <- make_pids_from_weights(
#'   pd1f$pid_weights[1,], dataset_n = length(pd1f$pid))
#'
#' # OR use a different threshold
#' new_threshold <-
#'   prob_score_range(criteria_1, relative_threshold = .9)$relative_score
#' pd1h <- make_pids_from_weights(
#'   pd1f$pid_weights[pd1f$pid_weights$prb.weight >= new_threshold,],
#'   dataset_n = length(pd1f$pid))
#'
#' # Fewer matches because only one record pair is selected
#' table(pd1g@pid_total > 1)
#' # More matches because more record pairs are selected
#' table(pd1h@pid_total > 1)
#'
#' @rdname links_wf
#' @export
links_af_probabilistic <- function(
    attribute, blocking_attribute = NULL, cmp_func = exact_match,
    attr_threshold = threshold_criteria(absolute_score = 1), probabilistic = TRUE, m_probability = .95,
    u_probability = NULL, score_threshold = threshold_criteria(absolute_score = 1), repeats_allowed = FALSE,
    permutations_allowed = FALSE, data_source = NULL, ignore_same_source = TRUE,
    display = "none",  missing_proxies = NA){
  tm_a <- Sys.time()
  err <- err_links_wf_probablistic_0(
    attribute = attribute, blocking_attribute = blocking_attribute,
    cmp_func = cmp_func, attr_threshold = attr_threshold,
    probabilistic = probabilistic, m_probability = m_probability,
    score_threshold = score_threshold, id_1 = NULL, id_2 = NULL,
    u_probability = u_probability)
  if(!isFALSE(err)) stop(err, call. = FALSE)

  if(!display %in% c("none")){
    rp_data <- di_report(
      duration = difftime(Sys.time(), tm_a), iteration = "Data validation",
      current_tot = length(attrs(attribute)[[1]]))
    tm_ia <- Sys.time()
    report <- list(rp_data)
    if(display %in% c("stats_with_report", "stats")){
      cat(paste0(rp_data[[1]], ": ", fmt(rp_data[[2]], "difftime"), "\n"))
    }
  }

  if(inherits(attribute, c("list", "data.frame"))){
    attribute <- attrs(.obj = attribute)
  }else if(inherits(attribute, c("matrix"))){
    attribute <- attrs(.obj = as.data.frame(attribute))
  }else if(inherits(attribute, c("d_attribute"))){
  }else{
    attribute <- attrs(attribute)
  }

  if(is.null(names(attribute))){
    names(attribute) <- paste0("var_", seq_len(length(attribute)))
  }

  # Attribute names
  attr_nm <- names(attribute)
  rd_n <- length(attribute[[1]])

  lgk <- unlist(lapply(attribute, function(x){
    if(is.number_line(x)){
      length(unique(x)) == 1
    }else{
      length(x[!duplicated(x)]) == 1
    }
  }), use.names = FALSE)
  if(any(lgk)){
    warning(paste0("Attributes with identicial values in every record are ignored:\n",
                   paste0("i - `", attr_nm[lgk], "` was ignored!", collapse = "\n")), call. = FALSE)
  }
  if(all(lgk)){
    stop("Linkage stopped because all attributes were ignored.", call. = FALSE)
  }
  if(!is.null(blocking_attribute)){
    if(all(is.na(blocking_attribute))){
      stop("Linkage stopped because all records have a missing (`NA`) `strata`.", call. = FALSE)
    }
  }
  attribute <- attribute[!lgk]
  attr_nm <- names(attribute)
  probs_repo <- prep_prob_link_args(
    attribute = attribute, m_probability = m_probability,
    u_probability = u_probability)

  thresh_repo <- prep_cmps_thresh(
    attr_nm = attr_nm, cmp_func = cmp_func, attr_threshold = attr_threshold,
    score_threshold = score_threshold)

  probs_repo$m_probability$x <- lapply(probs_repo$m_probability$x, mk_lazy_opt)
  probs_repo$u_probability$x <- lapply(probs_repo$u_probability$x, mk_lazy_opt)

  strata <- blocking_attribute
  if(!is.null(blocking_attribute)){
    strata <- combi(as.vector(strata))
    lgk <- blocking_attribute %in% missing_proxies
    strata[lgk] <- -seq_len(length(which(lgk)))
  }else{
    strata <- blocking_attribute
  }

  # Create record-pairs
  if(isTRUE(ignore_same_source) & !is.null(data_source)){
    r_pairs <- make_pairs_wf_source(
      seq_len(rd_n), strata = strata, repeats_allowed = repeats_allowed,
      permutations_allowed = permutations_allowed, data_source = data_source)
  }else{
    r_pairs <- make_pairs(
      seq_len(rd_n), strata = strata, repeats_allowed = repeats_allowed,
      permutations_allowed = permutations_allowed)
  }

  if(length(r_pairs$x_pos) == 0){
    pid_weights <- data.frame(sn_x = integer(0), sn_y = integer(0))
    if(!is.null(data_source)){
      pid_weights$source_x <-
        pid_weights$source_y <- integer(0)
    }
    wts <- lapply(c(attr_nm, "weight"), function(x) numeric(0))
    names(wts) <- paste0("cmp.", c(attr_nm, "weight"))
    pid_weights <- c(pid_weights, wts)
    if(isTRUE(probabilistic)){
      wts <- lapply(c(attr_nm, "weight"), function(x) numeric(0))
      names(wts) <- paste0("prb.", c(attr_nm, "weight"))
      pid_weights <- c(pid_weights, wts)
    }
    pid_weights$record.match <- logical(0)
    pid_weights <- as.data.frame(pid_weights)
    pids <- list(pid = as.pid(seq_len(rd_n)),
                 pid_weights = pid_weights)
    return(pids)
  }
  x <- lapply(attribute, function(k) k[r_pairs$x_pos])
  y <- lapply(attribute, function(k) k[r_pairs$y_pos])
  rp_n <- length(x[[1]])

  if(!display %in% c("none")){
    rp_data <- di_report(
      duration = difftime(Sys.time(), tm_ia), iteration = "Pairs created",
      current_tot = length(x[[1]]))
    tm_ia <- Sys.time()
    report <- c(report, list(rp_data))
    if(display %in% c("stats_with_report", "stats")){
      cat(paste0(rp_data[[1]], ": ", fmt(rp_data[[2]], "difftime"), "\n"))
    }
  }

  pid_weights <- prob_link(
    x = attrs(
      .obj = list(attribute = x,
                  m_probability = lapply(probs_repo$m_probability$x, function(k) k[r_pairs$x_pos]),
                  u_probability = lapply(probs_repo$u_probability$x, function(k) k[r_pairs$x_pos]),
                  sn = list(seq_len(length(x[[1]]))[r_pairs$x_pos]))),
    y = attrs(
      .obj = list(attribute = y,
                  m_probability = lapply(probs_repo$m_probability$x, function(k) k[r_pairs$y_pos]),
                  u_probability = lapply(probs_repo$u_probability$x, function(k) k[r_pairs$y_pos]),
                  sn = list(seq_len(length(x[[1]]))[r_pairs$y_pos]))),
    attr_threshold = thresh_repo$attr_threshold, return_weights = TRUE,
    score_threshold = thresh_repo$score_threshold, cmp_func = thresh_repo$cmp_func,
    probabilistic = probabilistic, missing_proxies = missing_proxies)
  if(!display %in% c("none")){
    rp_data <- di_report(
      duration = difftime(Sys.time(), tm_ia), iteration =  "Weights calculated",
      current_tot = length(x[[1]]))
    tm_ia <- Sys.time()
    report <- c(report, list(rp_data))
    if(display %in% c("stats_with_report", "stats")){
      cat(paste0(rp_data[[1]], ": ", fmt(rp_data[[2]], "difftime"), "\n"))
    }
  }

  # Output
  if(!is.null(data_source)){
    pid_weights <- cbind(
      data.frame(data_source[r_pairs$x_pos], data_source[r_pairs$y_pos],
                 stringsAsFactors = FALSE), pid_weights)
    colnames(pid_weights)[1:2] <- c("source_x", "source_y")
  }else{
    pid_weights <- as.data.frame(pid_weights)
  }

  pids <- pid_weights[c("sn_x", "sn_y", "record.match")]
  pids <- pids[as.logical(pids$record.match),]

  group_id <- make_ids(pids$sn_x, pids$sn_y, rd_n)
  pids <- make_pids(
    y_pos = group_id$group_id,
    x_pos = group_id$sn,
    pid_cri = as.integer(group_id$linked),
    iteration = rep(1L, length(group_id$sn)),
    link_id = sapply(group_id$link_id, identity),
    data_source = data_source)

  if(!display %in% c("none")){
    rp_data <- di_report(
      duration = difftime(Sys.time(), tm_ia), iteration = "`pid` created",
      current_tot = length(x[[1]]),
      current_tagged = nrow(pid_weights[pid_weights$record.match,]))
    tm_ia <- Sys.time()
    report <- c(report, list(rp_data))
    if(display %in% c("stats_with_report", "stats")){
      cat(paste0(rp_data[[1]], ": ", fmt(rp_data[[2]], "difftime"), "\n"))
    }
  }

  pids <- list(pid = pids, pid_weights = pid_weights)

  tm_z <- Sys.time()
  tms <- difftime(tm_z, tm_a)
  tms <- fmt(tms, "difftime")

  if(display %in% c("none_with_report", "progress_with_report", "stats_with_report")){
    pids$report <- as.list(do.call("rbind", lapply(report, as.data.frame)))
    class(pids$report) <- "d_report"
  }

  if(!display %in% c("none", "none_with_report")) cat("Records linked in ", tms, "!\n", sep = "")
  return(pids)
}

#' @rdname links_wf
#' @export
links_wf_probabilistic <- function(
    attribute, blocking_attribute = NULL, cmp_func = exact_match,
    attr_threshold = threshold_criteria(absolute_score = 1), probabilistic = TRUE, m_probability = .95,
    u_probability = NULL, score_threshold = threshold_criteria(absolute_score = 1), id_1 = NULL, id_2 = NULL,
    return_weights = FALSE, missing_proxies = NA, ...){

  args <- list(...)
  err <- err_links_wf_probablistic_0(
    attribute = attribute, blocking_attribute = blocking_attribute,
    cmp_func = cmp_func, attr_threshold = 1, probabilistic = probabilistic,
    m_probability = m_probability, u_probability = u_probability,
    score_threshold = 1, id_1 = id_1, id_2 = id_2)
  if(!isFALSE(err)) stop(err, call. = FALSE)

  if(inherits(attribute, c("list", "data.frame"))){
    attribute <- attrs(.obj = attribute)
  }else if(inherits(attribute, c("matrix"))){
    attribute <- attrs(.obj = as.data.frame(attribute))
  }else if(inherits(attribute,  c("d_attribute"))){
  }else{
    attribute <- attrs(attribute)
  }

  if(is.null(names(attribute))){
    names(attribute) <- paste0("var_", seq_len(length(attribute)))
  }

  # Attribute names
  attr_nm <- names(attribute)
  rd_n <- length(attribute[[1]])

  lgk <- unlist(lapply(attribute, function(x){
    if(is.number_line(x)){
      length(unique(x)) == 1
    }else{
      length(x[!duplicated(x)]) == 1
    }
  }), use.names = FALSE)
  if(any(lgk)){
    warning(paste0("Attributes with identicial values in every record are ignored:\n",
                   paste0("i - `", attr_nm[lgk], "` was ignored!", collapse = "\n")), call. = FALSE)
  }
  if(all(lgk)){
    stop("Linkage stopped since all attributes were ignored.", call. = FALSE)
  }
  attribute <- attribute[!lgk]
  attr_nm <- names(attribute)

  probs_repo <- prep_prob_link_args(
    attribute = attribute, m_probability = m_probability,
    u_probability = u_probability)
  thresh_repo <- prep_cmps_thresh(
    attr_nm = attr_nm, cmp_func = cmp_func, attr_threshold = attr_threshold,
    score_threshold = score_threshold)

  probs_repo$m_probability$x <- lapply(probs_repo$m_probability$x, function(x) if(length(x) == 1) rep(x, rd_n) else x)
  probs_repo$u_probability$x <- lapply(probs_repo$u_probability$x, function(x) if(length(x) == 1) rep(x, rd_n) else x)

  probs_repo$m_probability$x <- lapply(probs_repo$m_probability$x, mk_lazy_opt)
  probs_repo$u_probability$x <- lapply(probs_repo$u_probability$x, mk_lazy_opt)

  # Weight or probabilistic matching
  prob_link_wf <- function(x, y){
    wgt <- prob_link(
      x, y, attr_threshold = thresh_repo$attr_threshold,
      score_threshold = thresh_repo$score_threshold,
      return_weights = return_weights, probabilistic = probabilistic,
      cmp_func = thresh_repo$cmp_func, missing_proxies = missing_proxies)
    if(isFALSE(return_weights)){
      return(as.logical(wgt))
    }else{
      return(list(as.logical(wgt[,which(colnames(wgt) == "record.match")]),
                  wgt))
    }

  }

  # Identify identical records to skip repeat checks
  same_rec_func <- function(x, y){
    attr_n <- length(x$attribute)
    lgk <- sapply(seq_len(attr_n), function(i){
      lgk <- x$attribute[[i]] == y$attribute[[i]] |
        (x$attribute[[i]] %in% missing_proxies & y$attribute[[i]] %in% missing_proxies)
      lgk[is.na(lgk)] <- FALSE
      lgk
    })
    if(is.null(nrow(lgk))){
      sum(lgk) == attr_n
    }else{
      rowSums(lgk) == attr_n
    }
  }

  # Re-calculate weights for linked records
  if(any(names(args) == "sn")){
    sn <- args$sn
  }else{
    sn <- seq_len(rd_n)
  }
  x <- list(
    attribute = attribute, m_probability = probs_repo$m_probability$x,
    u_probability = probs_repo$u_probability$x, sn = list(sn))
  links_wf_sub_cri <- sub_criteria(
    attrs(.obj = x), match_funcs = prob_link_wf, equal_funcs = false)

  strata <- blocking_attribute
  if(!is.null(blocking_attribute)){
    strata <- combi(as.vector(strata))
    lgk <- blocking_attribute %in% missing_proxies
    strata[lgk] <- -seq_len(length(which(lgk)))
  }
  pids <- links(
    criteria = "place_holder", strata = strata,
    sub_criteria = list("cr1" = links_wf_sub_cri), missing_proxies = NULL, ...)

  if(return_weights & is.list(pids)){
    pids$pid_weights <- flatten_list(pids$export$mf)
    pids$pid_weights <- lapply(pids$pid_weights, as.data.frame)
    pids$pid_weights <- do.call(rbind, pids$pid_weights)
    row.names(pids$pid_weights) <- NULL
    pids$export <- NULL
  }


  # Output
  return(pids)
}


#' @rdname links_wf
#' @export
prob_score_range <- function(
    attribute, m_probability = .95, u_probability = NULL, relative_threshold = NULL){
  if(inherits(attribute, c("list", "data.frame"))){
    attribute <- attrs(.obj = attribute)
  }else if(inherits(attribute, c("matrix"))){
    attribute <- attrs(.obj = as.data.frame(attribute))
  }else if(inherits(attribute, c("d_attribute"))){
  }else{
    attribute <- attrs(attribute)
  }
  if(is.null(names(attribute))){
    names(attribute) <- paste0("var_", seq_len(length(attribute)))
  }

  if(is.null(u_probability)){
    u_probability <- lapply(attribute, function(x){
      x_cd <- match(x, x[!duplicated(x)])
      x_cd[is.na(x)] <- NA_real_
      r <- rle(x_cd[order(x_cd)])
      n <- r$lengths[match(x_cd, r$values)]
      p <- n/length(x_cd)
      p
    })
  }

  lgk <- unlist(lapply(attribute, function(x) length(x[!duplicated(x)]) == 1), use.names = FALSE)
  if(any(lgk)){
    warning(paste0("Attributes with identicial values in every record are ignored:\n",
                   paste0("i - `", names(attribute)[lgk], "` was ignored!", collapse = "\n")), call. = FALSE)

    attribute <- attribute[!lgk]
    u_probability <- u_probability[!lgk]
  }

  if(length(attribute) == 0){
    stop(paste0("All attributes have identicial values!"), call. = FALSE)
  }

  if(!inherits(m_probability, "list")){
    m_probability <- list(m_probability)
  }
  if(length(m_probability) != 1 & any(lgk[lgk])){
    m_probability <- m_probability[!lgk]
  }
  if(length(m_probability) == 1 & length(attribute) > 1){
    m_probability <- rep(m_probability, length(attribute))
  }

  min_score <- max_score <- c()
  for(i in seq_len(length(u_probability))){
    i.val <- attribute[[i]]
    curr_uprob <- u_probability[[i]]
    curr_mprob <- m_probability[[i]]

    curr_uprob[curr_uprob %in% c(0, 1)] <-
      curr_mprob[curr_mprob %in% c(0, 1)] <- NA

    curr_mprob <- range(curr_mprob, na.rm = TRUE)
    curr_uprob <- range(curr_uprob, na.rm = TRUE)

    # agreements
    pwts_a <- log2((curr_mprob[2]^2)/(curr_uprob[1]^2))
    # disagreements
    pwts_b <- log2((1 - (curr_mprob[1]^2))/(1 - (curr_uprob[2]^2)))

    max_score[i] <- pwts_a
    min_score[i] <- pwts_b
  }

  min_score <- rowSums(matrix(min_score, ncol = length(u_probability)))
  max_score <- rowSums(matrix(max_score, ncol = length(u_probability)))
  x <- list(
    minimum_score = min_score, mid_score = (min_score + max_score)/2,
    maximum_score = max_score)
  x$mid_scorce <- x$mid_score

  if(!is.null(relative_threshold)){
    if(all(relative_threshold >= 0 & relative_threshold <= 1)){
      x$relative_score <- ((max_score - min_score) * relative_threshold) + min_score
    }
  }
  x
}
