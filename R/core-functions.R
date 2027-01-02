#' Define parameters for SPRITE algorithm
#'
#' The SPRITE algorithm aims to construct possible distributions that conform to
#' observed/reported parameters. This function performs some checks and returns a list of these
#' parameters that can then be passed to the functions that actually generate
#' the distributions (e.g. \code{\link{find_possible_distribution}})
#'
#' Restrictions can be used to define how often a specific value should appear in the sample.
#' They need to be passed as a list in the form `value = frequency`. Thus, to specify that
#' there should be no 3s and five 4s in the distribution, you would pass
#' `restrictions_exact = list("3" = 0, "4" = 5)`. To specify that there should be at least
#' one 1 and one 7, you would pass `restrictions_minimum = list("1" = 1, "7" = 1)`. If you just want to
#' specify that the minimum and maximum values appear at least once (for instance when they are the
#' reported rather than possible range), you can use the shortcut `restrictions_minimum = "range"`. Finally,
#' for multi-item scales, name the response as precisely as needed to identify it. Exact lattice
#' matches take priority; rounded names are also accepted if they identify a unique response
#' (e.g., `list("1.67" = 0)` when `n_items = 3`). Decimal names retain trailing zeroes.
#' For three items, 4/3 rounds to 1.3 at one place and 1.33 at two, so "1.30" is invalid.
#' Ambiguous shorthand and duplicate restrictions
#' are rejected. Counts must be nonnegative integers, with their sum no greater than `n_obs`.
#'
#' @param mean The mean of the distribution
#' @param sd The standard deviation of the distribution
#' @param n_obs The number of observations (sample size), an integer of at least two for reconstruction.
#' @param min_val The minimum value
#' @param max_val The maximum value
#' @param m_prec The precision of the reported mean, as a nonnegative integer number of
#' decimal places (at most 308), consistent with the supplied value. Inferred from the
#' numeric value if omitted; specify it explicitly when the reported mean ends in zero.
#' @param sd_prec The precision of the reported standard deviation, with the same
#' requirements as `m_prec`. Specify it explicitly to preserve trailing zeroes.
#' @param n_items Positive integer number of items in scale, if distribution represents scale averages.
#' Defaults to 1, which represents any single-item measure.
#' @param restrictions_exact Restrictions on the exact frequency of specific responses, see Details
#' @param restrictions_minimum Restrictions on the minimum frequency of specific responses, see Details
#' @param dont_test By default, this function tests whether the mean is possible, given the sample size (GRIM-test) and whether
#' the standard deviation is possible, given mean and sample size (GRIMMER test), and fails otherwise. If you want to override this,
#' and run SPRITE anyway, you can set this to TRUE. This skips GRIM, GRIMMER, and SD-bound
#' checks; input validation and restriction checks still apply.
#'
#' @return A named list of parameters, pre-processed for further rsprite2 functions.
#'
#' @examples
#'
#' set.seed(1234) #To get reproducible results
#'
#' # Simple case
#' sprite_parameters <- set_parameters(mean = 2.2, sd = 1.3, n_obs = 20, min_val = 1, max_val = 5)
#' find_possible_distribution(sprite_parameters)
#'
#' # With restrictions
#' sprite_parameters <- set_parameters(mean = 1.95, sd = 1.55, n_obs = 20,
#'                                     min_val = 1, max_val = 5, n_items = 3,
#'                                     restrictions_exact = list("3"=0, "3.67" = 2),
#'                                     restrictions_minimum = "range")
#' find_possible_distribution(sprite_parameters)
#'
#' @export

set_parameters <- function(mean, sd, n_obs, min_val, max_val,
                           m_prec = NULL, sd_prec = NULL,
                           n_items = 1, restrictions_exact = NULL,
                           restrictions_minimum = NULL,
                           dont_test = FALSE) {
  assert_number(mean, finite = TRUE)
  assert_number(sd, lower = 0, finite = TRUE)
  assert_int(n_obs, lower = 2)
  assert_int(n_items, lower = 1)
  assert_int(min_val)
  assert_int(max_val)
  assert_flag(dont_test)
  if (is.null(m_prec)) m_prec <- .infer_prec(mean)
  if (is.null(sd_prec)) sd_prec <- .infer_prec(sd)
  assert_count(m_prec)
  assert_count(sd_prec)
  .assert_reported(mean, m_prec, "mean")
  .assert_reported(sd, sd_prec, "sd")

  if (min_val >= max_val) stop("max_val needs to be larger than min_val")
  if (mean < min_val || mean > max_val) {
    stop("The mean is outside the possible range, which is impossible - please check inputs.")
  }

  if (!dont_test) {
    if (!GRIM_test(mean, n_obs, m_prec, n_items, quiet = TRUE)) {
      stop("The mean is not consistent with this number of observations (fails GRIM test). ",
           "You can use GRIM_test() to identify the closest possible mean and try again.")
    }
    if (!GRIMMER_test(mean, sd, n_obs, m_prec, sd_prec, n_items, quiet = TRUE)) {
      stop("The standard deviation is not consistent with this mean and number of observations (fails GRIMMER test). ",
           "For details, see ?GRIMMER_test.")
    }
    sd_limits <- .sd_limits(n_obs, mean, min_val, max_val, m_prec, sd_prec, n_items, quiet = TRUE)
    reported <- round(sd, sd_prec)
    if (any(!is.finite(sd_limits)) || reported < sd_limits[1] || reported > sd_limits[2]) {
      stop("The standard deviation is outside the possible range, given the other parameters. ",
           "It should be between ", sd_limits[1], " and ", sd_limits[2], ".")
    }
  }

  if (identical(restrictions_minimum, "range")) {
    restrictions_minimum <- stats::setNames(list(1, 1), c(min_val, max_val))
  }
  poss_values <- min_val + seq.int(0, (max_val - min_val) * n_items) / n_items
  exact <- .normalise_restrictions(restrictions_exact, poss_values, "restrictions_exact")
  minimum <- .normalise_restrictions(restrictions_minimum, poss_values, "restrictions_minimum")
  if (any(minimum$indices %in% exact$indices)) {
    stop("Several restrictions for same value found. Ensure there is only one restriction (exact or minimum) per response.")
  }
  restrictions_exact <- exact$restrictions
  restrictions_minimum <- minimum$restrictions
  n_fixed <- sum(unlist(restrictions_exact), unlist(restrictions_minimum))
  if (n_fixed > n_obs) stop("Restriction counts exceed n_obs.")
  fixed_responses <- c(rep(poss_values[minimum$indices], unlist(restrictions_minimum)),
                       rep(poss_values[exact$indices], unlist(restrictions_exact)))
  fixed_values <- poss_values[exact$indices]
  restriction_values <- list(exact = fixed_values, minimum = poss_values[minimum$indices])
  possible_values <- poss_values[!seq_along(poss_values) %in% exact$indices]
  if (!length(possible_values) && n_fixed < n_obs) {
    stop("Exact restrictions leave no allowed responses for the remaining observations.")
  }

  out <- .named_list(mean, sd, n_obs, min_val, max_val, m_prec, sd_prec, n_items, restrictions_minimum, restrictions_exact, possible_values, fixed_values, fixed_responses, n_fixed, restriction_values)

  class(out) <- c("sprite_parameters", class(out))

  out
}

.normalise_restrictions <- function(restrictions, possible_values, label) {
  if (is.null(restrictions) || identical(restrictions, list())) {
    return(list(restrictions = list(), indices = integer()))
  }
  assert_list(restrictions, names = "named", .var.name = label)
  indices <- vapply(seq_along(restrictions), function(i) {
    assert_count(restrictions[[i]], .var.name = paste0(label, "[[", i, "]]"))
    key <- trimws(names(restrictions)[i])
    value <- suppressWarnings(as.numeric(key))
    if (length(value) != 1L || !is.finite(value)) {
      stop("Invalid names in ", label, ": response names must be finite numbers.")
    }
    matches <- which(.equalish(possible_values, value))
    # Accept a rounded response name only when its supplied precision is unambiguous.
    if (!length(matches)) {
      # Unlike numeric statistics, a decimal response name retains trailing zeroes.
      precision <- if (grepl("^[+-]?[0-9]*[.][0-9]+$", key)) {
        nchar(sub(".*[.]", "", key))
      } else .infer_prec(value)
      matches <- which(.equalish(round(possible_values, precision), value))
    }
    if (length(matches) != 1L) {
      stop("Invalid names in ", label, ": '", names(restrictions)[i],
           "' must identify exactly one possible response value; use more decimal places if needed.")
    }
    matches
  }, integer(1))
  if (anyDuplicated(indices)) stop("Several restrictions for same value found in ", label, ".")
  ordering <- order(indices)
  indices <- indices[ordering]
  restrictions <- restrictions[ordering]
  names(restrictions) <- vapply(possible_values[indices], format, character(1),
                                digits = 15, trim = TRUE, decimal.mark = ".")
  list(restrictions = restrictions, indices = indices)
}

# Restore the caller's RNG state after an explicitly seeded search, including errors.
.local_seed <- function(seed) {
  if (is.null(seed)) return(function() invisible(NULL))
  assert_int(seed)
  existed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  previous <- if (existed) get(".Random.seed", envir = .GlobalEnv) else NULL
  set.seed(seed)
  function() {
    if (existed) assign(".Random.seed", previous, envir = .GlobalEnv)
    else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) rm(".Random.seed", envir = .GlobalEnv)
  }
}

.named_list <- function(...) {
  out <- list(...)
  names(out) <- as.list(match.call())[-1]
  out
}

#' Find several possible distributions.
#'
#' This function aims to find several possible distribution that would give rise to
#' the observed sample parameters. For that, you need to pass a list of parameters,
#' created with \code{\link{set_parameters}}
#'
#' A successful search supplies one compatible reconstruction. Search failure does not prove
#' impossibility, and the frequencies with which reconstructions are found do not estimate
#' probabilities for the original data. Rounding ties are accepted in either direction.
#' If the search cannot initialise a sample with the requested mean, it stops
#' with an error before trying to match the SD. This can also happen with
#' feasible restrictions.
#'
#' @param parameters List of parameters, see \code{\link{set_parameters}}
#' @param n_distributions The target number of distributions to return.
#' @param seed An integer to use as the seed for random number generation. Set this in scripts to ensure reproducibility.
#' Explicit seeds leave the caller's random number generator state unchanged.
#' @param return_tibble Should a tibble, rather than a list, be returned? Requires the `tibble`-package, ignored if that package is not available.
#' @param return_failures Should distributions that failed to produce the desired SD be returned? Defaults to false
#'
#' @return A tibble or list (depending on the `return_tibble` argument) with:
#' \item{outcome}{success or failure - character}
#' \item{distribution}{The distribution that was found (if success) / whose SD came closest to the target during the search (if failure) - numeric}
#' \item{mean}{The exact mean of the distribution - numeric}
#' \item{sd}{The SD of the distribution that was found (success) / that came closest (failure) - numeric}
#' \item{iterations}{The number of SD adjustments attempted on the first search that found this distribution.
#' Zero if its initial candidate succeeded; on failure, the total number attempted.}
#'
#' @examples
#'
#' sprite_parameters <- set_parameters(mean = 2.2, sd = 1.3, n_obs = 20,
#'                                     min_val = 1, max_val = 5)
#'
#' find_possible_distributions(sprite_parameters, 5, seed = 1234)
#'
#' @export


find_possible_distributions <- function(parameters, n_distributions = 10, seed = NULL, return_tibble = TRUE, return_failures = FALSE) {

  assert_class(parameters, "sprite_parameters")
  assert_count(n_distributions)
  assert_flag(return_tibble)
  assert_flag(return_failures)
  restore_seed <- .local_seed(seed)
  on.exit(restore_seed(), add = TRUE)

  outcome <- character()
  distributions <- list()
  found_sd <- found_mean <- iterations <- numeric()
  n_found <- duplications <- failures <- 0L

  for (i in seq_len(n_distributions * rSprite.maxDupLoops)) {
    res <- find_possible_distribution(parameters, seed = NULL)
    res$values <- sort(res$values)
    # Compute metadata from the representation actually returned.
    res$mean <- mean(res$values)
    res$sd <- sd(res$values)
    failures <- if (res$outcome == "success") 0L else failures + 1L
    duplicate <- any(vapply(distributions, identical, logical(1), res$values))
    if (duplicate) {
      duplications <- duplications + 1L
    } else {
      duplications <- 0L
      distributions <- c(list(res$values), distributions)
      outcome <- c(res$outcome, outcome)
      found_sd <- c(res$sd, found_sd)
      found_mean <- c(res$mean, found_mean)
      iterations <- c(res$iterations, iterations)
      n_found <- sum(outcome == "success")
    }
    if (n_found >= n_distributions) break
    if (failures >= 10L) {
      warning("No successful distribution found in last 10 attempts. Exiting. ",
              "Search failure does not establish that no possible distribution exists.")
      break
    }
    # Heuristic stopping rule: search outcomes are not uniformly sampled.
    max_duplications <- max(round(log(0.00001) / log(n_found / (n_found + 1))), 100)
    if (duplications > max_duplications) break
  }

  if (n_found < n_distributions) message("Only ", n_found, " matching distributions could be found. You can try again - given that SPRITE is based on random number generation, more distributions might be found then.")

    if (return_tibble & suppressWarnings(requireNamespace("tibble", quietly = TRUE))) {
      out <- tibble::tibble(id = seq_along(outcome), outcome = outcome, distribution = distributions, mean = found_mean, sd = found_sd, iterations = iterations)
      class(out) <- c("sprite_distributions", class(out))
      attr(out, "parameters") <- parameters
      if(!return_failures) return(out[out$outcome == "success",])
      out
    } else {
      if(!return_failures) {
        successes <- outcome == "success"
      return(list(outcome = outcome[successes], distribution = distributions[successes], mean = found_mean[successes], sd = found_sd[successes], iterations = iterations[successes]))
      }
      list(outcome = outcome, distribution = distributions, mean = found_mean, sd = found_sd, iterations = iterations)
    }

}

#' Find a possible distribution.
#'
#' This function aims to find a possible distribution that would give rise to
#' the observed sample parameters. For that, you need to pass a list of parameters,
#' best created with \code{\link{set_parameters}}
#'
#' A successful search supplies one compatible reconstruction. Search failure does not prove
#' impossibility, and the frequencies with which reconstructions are found do not estimate
#' probabilities for the original data. Rounding ties are accepted in either direction.
#' If the search cannot initialise a sample with the requested mean, it stops
#' with an error before trying to match the SD. This can also happen with
#' feasible restrictions.
#'
#' @param parameters List of parameters, see \code{\link{set_parameters}}
#' @param seed An integer to use as the seed for random number generation. Set this in scripts to ensure reproducibility.
#' Explicit seeds leave the caller's random number generator state unchanged.
#' @param values_only Should only values or a more informative list be returned. See Value section.
#'
#' @return Unless `values_only = TRUE`, a list with:
#' \item{outcome}{success or failure - character}
#' \item{values}{The distribution that was found (if success) / whose SD came closest to the target during the search (if failure) - numeric}
#' \item{mean}{The exact mean of the distribution - numeric}
#' \item{sd}{The SD of the distribution that was found (success) / that came closest (failure) - numeric}
#' \item{iterations}{The number of SD adjustments attempted; zero if the initial candidate succeeds.
#' On failure, this is the total attempted, even if the closest candidate was found earlier.}
#' With `values_only = TRUE`, the function returns the distribution on success
#' and NULL if the SD search fails. An initialisation error still stops the search.
#'
#' @examples
#' sprite_parameters <- set_parameters(mean = 2.2, sd = 1.3, n_obs = 20,
#'                                     min_val = 1, max_val = 5)
#' find_possible_distribution(sprite_parameters)
#'
#' @export
#'


find_possible_distribution <- function(parameters, seed = NULL, values_only = FALSE) {

  assert_class(parameters, "sprite_parameters")
  assert_flag(values_only)
  restore_seed <- .local_seed(seed)
  on.exit(restore_seed(), add = TRUE)

  rN <- parameters$n_obs - parameters$n_fixed
  vec <- parameters$possible_values[sample.int(length(parameters$possible_values), rN, replace = TRUE)]
  max_loops <- parameters$n_obs * length(parameters$possible_values)
  vec <- .adjust_mean(max_loops, vec, parameters$fixed_responses, parameters$mean,
                      parameters$m_prec, parameters$possible_values)

  maxLoops <- min(max(round(parameters$n_obs * length(parameters$possible_values)^2),
                     rSprite.maxDeltaLoopsLower), rSprite.maxDeltaLoopsUpper)
  if (!length(vec) || length(parameters$possible_values) < 2L) maxLoops <- 0L
  best <- NULL
  best_distance <- Inf
  for (i in 0:maxLoops) {
    candidate <- c(vec, parameters$fixed_responses)
    current_sd <- sd(candidate)
    distance <- abs(current_sd - parameters$sd)
    if (distance < best_distance) {
      best <- candidate
      best_distance <- distance
    }
    if (.rounding_compatible(current_sd, parameters$sd, parameters$sd_prec) &&
        .valid_reconstruction(candidate, parameters)) {
      if (values_only) return(candidate)
      return(list(outcome = "success", values = candidate, mean = mean(candidate),
                  sd = current_sd, iterations = i))
    }
    if (i == maxLoops) break
    vec <- .shift_values(vec, parameters$mean, parameters$sd, parameters$min_val,
                         parameters$max_val, parameters$m_prec, parameters$sd_prec,
                         parameters$fixed_responses, parameters$possible_values, parameters$fixed_values)
  }
  if (values_only) return(NULL)
  list(outcome = "failure", values = best, mean = mean(best), sd = sd(best), iterations = maxLoops)
}

.valid_reconstruction <- function(values, parameters) {
  if (length(values) != parameters$n_obs || any(!is.finite(values)) ||
      any(values < parameters$min_val | values > parameters$max_val) ||
      any(!values %in% c(parameters$possible_values, parameters$fixed_values)) ||
      !.rounding_compatible(mean(values), parameters$mean, parameters$m_prec)) return(FALSE)
  counts_match <- function(restrictions, exact) {
    targets <- parameters$restriction_values[[if (exact) "exact" else "minimum"]]
    # Support parameter objects created by older package versions.
    if (is.null(targets)) {
      lattice <- sort(unique(c(parameters$possible_values, parameters$fixed_values)))
      normalised <- .normalise_restrictions(restrictions, lattice, "restrictions")
      restrictions <- normalised$restrictions
      targets <- lattice[normalised$indices]
    }
    all(vapply(seq_along(restrictions), function(i) {
      count <- sum(.equalish(values, targets[i]))
      if (exact) count == restrictions[[i]] else count >= restrictions[[i]]
    }, logical(1)))
  }
  counts_match(parameters$restrictions_exact, TRUE) &&
    counts_match(parameters$restrictions_minimum, FALSE)
}

.adjust_mean <- function(max_iter, vec, fixed_vals, target_mean, m_prec, poss_values) {
  for (i in 0:max_iter) {
    current_mean <- mean(c(vec, fixed_vals))
    if (.rounding_compatible(current_mean, target_mean, m_prec)) return(vec)
    if (i == max_iter || !length(vec) || length(poss_values) < 2L) break
    increase <- current_mean < target_mean
    possible_bump <- which(if (increase) vec < max(poss_values) else vec > min(poss_values))
    if (!length(possible_bump)) break
    bump <- possible_bump[as.integer(runif(1) * length(possible_bump)) + 1L]
    vec[bump] <- poss_values[match(vec[bump], poss_values) + if (increase) 1L else -1L]
  }
  stop("Couldn't initialize data with correct mean. This might be because the restrictions cannot be satisfied.")
}

.shift_values <- function(vec, target_mean, target_sd, min_val, max_val, m_prec = 2, sd_prec, fixed_responses, poss_non_restricted, fixed_vals) { #poss_vals are only those not

  # Backup
  vec_original <- vec

  # Decide if we want to increment or decrement first.
  incFirst <- sample(c(TRUE, FALSE), 1)

  # Decide if we need to increase or decrease the SD.
  fullVec <- c(vec, fixed_responses)
  increaseSD <- (sd(fullVec) < target_sd)

  if (!length(vec) || length(poss_non_restricted) < 2L) return(vec_original)
  poss_values <- sort(unique(c(poss_non_restricted, fixed_vals)))
  # Count full-lattice steps: floating gaps can differ at large scale offsets.
  allowed_indices <- match(poss_non_restricted, poss_values)
  gaps <- diff(allowed_indices)

  maxToInc <- poss_non_restricted[length(poss_non_restricted) - 1] # maximum value that we can increment
  minToDec <- poss_non_restricted[2] # minimum value that we can decrement

  # Select an element to increment or decrement.
  # For better performance, we select from unique elements only; this means that any number that appears in the vector is
  #  equally likely to be chosen regardless of how often it appears. I'm not sure if this is good or bad.
  # TK - check performance impact.
  uniqueCanBump1 <- !duplicated(vec)

  # The element that we change should be less than the maximum (increment) or greater than the minimum (decrement).
  notEdge1 <- if (incFirst) (vec <= maxToInc) else (vec >= minToDec)
  indexCanBump1 <- uniqueCanBump1 & notEdge1

  # If we can't find an element to change, just return the original vector and let our caller sort it out.
  if (sum(indexCanBump1) == 0) {
    return(vec_original)
  }

  # Unless we have no other choice:
  # - If we want to make the SD larger, there is no point in incrementing the smallest element, or decrementing the largest
  # - If we want to make the SD smaller, there is no point in decrementing the smallest element, or incrementing the largest
  if (increaseSD) {
    noPoint1 <- if (incFirst) (vec == min(vec)) else (vec == max(vec))
  } else {
    noPoint1 <- if (incFirst) (vec == maxToInc) else (vec == minToDec)
  }
  indexCanBump1Try <- indexCanBump1 & (!noPoint1)
  if (any(indexCanBump1Try)) {
    indexCanBump1 <- indexCanBump1Try
  }

  whichCanBump1 <- which(indexCanBump1)
  whichWillBump1 <- whichCanBump1[as.integer(runif(1) * length(whichCanBump1)) + 1]
  willBump1 <- vec[whichWillBump1]
  new1 <- poss_non_restricted[which(poss_non_restricted == willBump1) + ifelse(incFirst, 1, -1)]
  gap1 <- match(new1, poss_values) - match(willBump1, poss_values)
  vec[whichWillBump1] <- new1

  # At this point we can decide to only change one of the elements (decrement one without incrementing another, or vice versa).
  # This enables us to explore different means that still round to the same target value.
  # So here we perform the first increment or decrement first, and see if the mean is still GRIM-consistent with the target mean.
  # If it is, then in a proportion of cases we don't adjust the other cell.
  newFullVec <- c(vec, fixed_responses)
  newMean <- mean(newFullVec)
  meanChanged <- (!.rounding_compatible(newMean, target_mean, m_prec)) # new mean is no longer GRIM-consistent

  if (meanChanged || (runif(1) < 0.4)) {
    vecBump2 <- vec # make a scratch copy of the input vector so we can change it
    vecBump2[whichWillBump1] <- NA # remove the element chosen in part 1...
    uniqueCanBump2 <- !duplicated(vecBump2) # ... but if there was more than one copy of that, it's still a candidate
    notEdge2 <- if (!incFirst) (vecBump2 <= maxToInc) else (vecBump2 >= minToDec)
    indexCanBump2 <- uniqueCanBump2 & notEdge2 & (!is.na(vecBump2))

    # If we can't find an element to change in the opposite direction to the first, then if the mean with the first change is still OK,
    #  we return either the vector with that change. Otherwise we return the original vector and let our caller sort it out.
    if (sum(indexCanBump2) == 0) {
      return(if (meanChanged) vec_original else vec)
    }

    # Unless we have no other choice:
    # - If we want to make the SD larger:
    #   - If in step 1 we chose an element to increment, there is no point in now changing (decrementing) a larger one
    #   - If in step 1 we chose an element to decrement, there is no point in now changing (incrementing) a smaller one
    # - If we want to make the SD smaller:
    #   - If in step 1 we chose an element to increment, there is no point in now changing (decrementing) a smaller one
    #   - If in step 1 we chose an element to decrement, there is no point in now changing (incrementing) a larger one
    # There is also no point in incrementing an element that is equal to the new value of the one that we have already chosen.
    noPoint2 <- ((if (increaseSD == incFirst) (vec > willBump1) else (vec < willBump1)) |
      (vec == (new1))
    )
    indexCanBump2Try <- indexCanBump2 & (!noPoint2)
    if (any(indexCanBump2Try)) {
      indexCanBump2 <- indexCanBump2Try
    }

    whichCanBump2 <- which(indexCanBump2)
    whichWillBump2 <- whichCanBump2[as.integer(runif(1) * length(whichCanBump2)) + 1]
    willBump2 <- vec[whichWillBump2]
    new2 <- poss_non_restricted[which(poss_non_restricted == willBump2) + ifelse(incFirst, -1, 1)]
    gap2 <- match(new2, poss_values) - match(willBump2, poss_values)

    gap_resolved <- NA
    # Go into restricted values handling only when necessary - should be good for performance, but
    # leads to more complex backtracking here.
    if (!.equalish(abs(gap1), abs(gap2))) {
      gap_resolved <- FALSE
      poss <- which(.equalish(gaps, abs(gap1)))
      if (length(poss) > 1) {
        low <- poss_non_restricted[poss]
        up <- poss_non_restricted[poss + 1]
        if (incFirst) {
          # Should not now move down from target - otherwise we are simply reversing course
          target <- which(up == new1)
        } else {
          target <- which(low == new1)
        }
        up <- up[-target]
        low <- low[-target]

        if (incFirst) {
          from <- up[up %in% vec]
          to <- low[up %in% vec]
        } else {
          to <- up[low %in% vec]
          from <- low[low %in% vec]
        }
        if (length(from) > 0) {
          replace <- sample(seq_along(from), 1)
          vec[cumsum(cumsum(vec == from[replace])) == 1] <- to[replace]
          gap_resolved <- TRUE
        }
      }

      if (!gap_resolved) {
        # Cannot do a single second replacement without undoing change so far
        restricted_runs <- rle(poss_values %in% poss_non_restricted)
        longest_run <- max(restricted_runs$lengths[restricted_runs$values == FALSE])
        vec_backup <- vec
        for (i in seq_len(longest_run)) {
          vec <- vec_backup
          replaced <- 0
          i <- i + 1 # Gap of 1 suggest 2 steps might be needed
          poss <- which(.equalish(gaps, abs(gap1) / i))
          if (length(poss) > 0) {
            low <- poss_non_restricted[poss]
            up <- poss_non_restricted[poss + 1]

            for (j in seq_len(i)) {
              if (incFirst) {
                from <- up[up %in% vec]
                to <- low[up %in% vec]
              } else {
                to <- up[low %in% vec]
                from <- low[low %in% vec]
              }
              if (length(from) > 0) {
                replaced <- replaced + 1
                replace <- sample(seq_along(from), 1)
                vec[cumsum(cumsum(vec == from[replace])) == 1] <- to[replace]
              } else {
                break
              }
            }
            if (replaced == i) {
              gap_resolved <- TRUE
              break
            }
          }
        }


        if (!gap_resolved) {
          # Discard partial repairs; retain the first move only if its mean was compatible.
          return(if (meanChanged) vec_original else vec_backup)
        }
      }
    } else {
      vec[whichWillBump2] <- new2
    }
  }

   newFullVec <- c(vec, fixed_responses)
  newMean <- mean(newFullVec)
  meanChanged <- (!.rounding_compatible(newMean, target_mean, m_prec)) # new mean is no longer GRIM-consistent

  # Floating point issues lead to mean drift with multi-item scales - curtail this straight-away
  if (meanChanged) return(vec_original)

  #if(!.equalish(sum(added), sum(removed)) & meanChanged) browser()

    #message(gap_resolved, "Mean diff detected when adding ", added, " while removing ", removed)

  return(vec)

}

.equalish <- function(x, y, tol = rSprite.dust) {
  x <= (y + tol) &
    x >= (y - tol)
}

#' GRIM test for mean
#'
#' This function tests whether a given mean (with a specific precision) can
#' result from a sample of a given size based on integer responses to one or more
#' items. The test is based on Brown & Heathers (2017).
#'
#' @inheritParams set_parameters
#' @param return_values A logical value. *ignored if `return_list = TRUE`*.
#'   If `FALSE` (the default), the function
#'   returns a simple `TRUE` or `FALSE`. If `TRUE`, it returns a numeric
#'   vector of all possible means that are consistent with the parameters.
#'   If the test fails when `return_values = TRUE`, a warning is issued and
#'   the closest consistent mean is returned. If there are two equally close
#'   means, both are returned.
#' @param return_list A logical value. If `FALSE` (the default), the function's
#'   return type is determined by `return_values`. If `TRUE`, the function
#'   instead returns a list containing two elements: a logical `passed` flag
#'   and a numeric vector `values` containing the relevant means.
#' @param quiet Suppress warnings.
#' @param min_val,max_val (Optional) Scale minimum and maximum, as integers. If both are
#'   provided, a mean outside the scale fails the test, and only means that fall within
#'   the scale are returned. This is mostly useful for automated checks of many results.
#'
#' @details The GRIM test can only detect errors if the number of observations
#'   *multiplied by the number of items* is smaller than 10 to the power of the
#'   number of decimal places reported. For means reported to two decimal places,
#'   that requires fewer than 100 observations for single-item measures, but fewer
#'   than 20 observations for the average of five items. In larger samples, every mean
#'   passes. `GRIM_test()` then issues a warning, because `TRUE` carries no information.
#'
#'   A mean exactly halfway between two reports is compatible with either.
#'   Logical-only requests compare interval endpoints without enumerating
#'   possible means. Value and list requests stop if more than one million
#'   candidates would need enumeration. Inputs beyond reliable integer
#'   arithmetic also stop with an informative error.
#'
#' @return The return type depends on the arguments. By default, a logical scalar
#'   (`TRUE` or `FALSE`). If `return_values = TRUE`, a numeric vector is returned.
#'   If `return_list = TRUE`, a list is returned.
#' @export
#'
#' @examples
#' # A sample of 28 integers cannot result in a mean of 5.19.
#' GRIM_test(mean = 5.19, n_obs = 28)
#'
#' # To find the closest possible mean, set return_values to TRUE
#' GRIM_test(mean = 5.19, n_obs = 28, return_values = TRUE)
#'
#' # To get a detailed list containing both the logical result and the values
#' GRIM_test(mean = 5.19, n_obs = 28, return_list = TRUE)
#'
#' # With the scale limits, impossible means outside the scale also fail
#' GRIM_test(mean = 5.25, n_obs = 20, min_val = 1, max_val = 5)
#'
#' @references
#' \insertRef{brown2017grim}{rsprite2}


GRIM_test <- function(mean, n_obs, m_prec = NULL, n_items = 1,
                      return_values = FALSE, return_list = FALSE, quiet = FALSE,
                      min_val = NULL, max_val = NULL) {
  assert_number(mean, finite = TRUE)
  assert_count(n_obs, positive = TRUE)
  assert_count(n_items, positive = TRUE)
  assert_int(min_val, null.ok = TRUE)
  assert_int(max_val, null.ok = TRUE)
  if (xor(is.null(min_val), is.null(max_val))) stop("Supply both `min_val` and `max_val`, or neither.")
  if (!is.null(min_val)) assert_int(max_val, lower = min_val)
  assert_flag(return_values)
  assert_flag(return_list)
  assert_flag(quiet)
  prec_inferred <- is.null(m_prec)
  if (prec_inferred) m_prec <- .infer_prec(mean)
  .assert_reported(mean, m_prec, "mean")
  effective_n <- as.double(n_obs) * n_items
  .assert_exact_integer(c(effective_n, mean * effective_n))

  if (effective_n >= 10^m_prec && !quiet) {
    whole <- function(x) format(x, big.mark = ",", scientific = FALSE)
    warning("The sample size (", whole(n_obs), " observations x ", n_items, " item(s) = ", whole(effective_n),
            ") is too big for the GRIM test to detect errors in a mean reported to ", m_prec,
            " decimal place(s). GRIM is only informative when observations x items < ", whole(10^m_prec),
            " (e.g., for means reported to two decimal places: N < 100 for *single-item* measures, ",
            "but N < 20 for the average of five items).",
            if (prec_inferred) " If the reported mean ended in zero, set `m_prec` to the number of decimal places reported.")
  }

  offset <- round(mean)
  bounds <- .mean_bounds(mean, m_prec, effective_n)
  lower <- bounds[1]
  upper <- bounds[2]
  .assert_exact_integer(c(lower, upper))
  limits <- c(-Inf, Inf)
  if (!is.null(min_val)) {
    limits <- (c(min_val, max_val) - offset) * effective_n
    lower <- max(lower, limits[1])
    upper <- min(upper, limits[2])
    if (!quiet && (mean < min_val || mean > max_val)) {
      warning("The mean is outside the possible scale range (min_val to max_val).")
    }
  }
  passed <- lower <= upper
  if (!return_values && !return_list) return(passed)

  if (passed) {
    values <- offset + .integer_sequence(lower, upper) / effective_n
  } else {
    centred_mean <- round(mean - offset, m_prec)
    neighbours <- c(floor(centred_mean * effective_n), ceiling(centred_mean * effective_n))
    neighbours <- pmin(pmax(neighbours, limits[1]), limits[2]) / effective_n
    candidates <- sort(unique(c(round_down(neighbours, m_prec), round_up(neighbours, m_prec))))
    distances <- abs(candidates - centred_mean)
    values <- offset + candidates[distances <= min(distances) + 4 * .Machine$double.eps]
    if (!quiet && !return_list) {
      warning("Mean ", mean, " fails GRIM test - closest consistent value(s): ",
              paste(values, collapse = ", "))
    }
  }
  if (return_list) return(list(passed = passed, values = values))
  values
}

GRIM_test_old <- function(mean, n_obs, m_prec = NULL, n_items = 1, return_values = FALSE, ...) {

  if ("return_list" %in% names(list(...))) stop("`return_list` argument is only implemented in the new `GRIM_test` function.")

  if (is.null(m_prec)) {
    m_prec <- .infer_prec(mean)
  }

  assert_count(m_prec)
  assert_count(n_obs, positive = TRUE)
  assert_count(n_items, positive = TRUE)
  assert_flag(return_values)
  assert_number(mean, finite = TRUE)

  if (n_obs * n_items > 10 ^ m_prec) {
    warning("The sample size (x number of items) is too big compared to the precision of the reported mean. The GRIM test is only meaningful when N < 10 ^ precision (e.g. N < 100 for means reported to two decimal places).")
  }

  int <- round(mean * n_obs * n_items) # nearest integer
  frac <- int / (n_obs * n_items) # mean resulting from nearest integer
  dif <- abs(mean - frac)
  granule <- ((0.1^m_prec) / 2) + rSprite.dust # allow for rounding errors
  if (dif > granule) {
    if (!return_values) {
      return(FALSE)
    }
    valid_mean <- round(frac, m_prec)
    prec_format <- paste("%.", m_prec, "f", sep = "")
    warning("Mean ", sprintf(prec_format, mean), " fails GRIM test - closest consistent value: ", sprintf(prec_format, valid_mean))
    return(valid_mean)
  } else {
    if (!return_values) {
      return(TRUE)
    }
    possible_means <- frac
    i <- 1
    original_int <- int
    while (TRUE) {
      int <- int + i
      frac <- int / (n_obs * n_items) # mean resulting from nearest integer
      dif <- abs(mean - frac)
      if (dif > granule) break()
      possible_means <- c(possible_means, frac)
      i <- i + 1
    }
    i <- 1
    int <- original_int
    while (TRUE) {
      int <- int - i
      frac <- int / (n_obs * n_items) # mean resulting from nearest integer
      dif <- abs(mean - frac)
      if (dif > granule) break()
      possible_means <- c(possible_means, frac)
      i <- i + 1
    }
    return(possible_means)
  }

  stop("Branching error - should not get here")
}



# Helpers ---------------------------------------------------------------
round_down <- function(number, decimals, tolerance = rSprite.dust) {
  p <- 10^decimals
  scaled <- number * p
  is_halfway <- is.finite(scaled) & abs(scaled - floor(scaled) - 0.5) < tolerance
  ifelse(is_halfway, floor(scaled) / p, round(number, digits = decimals))
}
round_up <- function(number, decimals, tolerance = rSprite.dust) {
  p <- 10^decimals
  scaled <- number * p
  is_halfway <- is.finite(scaled) & abs(scaled - floor(scaled) - 0.5) < tolerance
  ifelse(is_halfway, ceiling(scaled) / p, round(number, digits = decimals))
}


# Closed-interval SD limits --------------------------------------------
.sd_limits <- function(n_obs, mean, min_val, max_val,
                       m_prec = NULL, sd_prec = NULL,
                       n_items = 1, quiet = FALSE) {
  if (is.null(m_prec)) m_prec <- .infer_prec(mean)
  if (is.null(sd_prec)) sd_prec <- m_prec
  if (!GRIM_test(mean, n_obs, m_prec, n_items, quiet = quiet)) {
    if (!quiet) warning("`GRIM_test` failed, so no range for SDs can be calculated.")
    return(c(NA_real_, NA_real_))
  }
  if (n_obs == 1) {
    if (!quiet) warning("SD undefined for single observation")
    return(c(NA_real_, NA_real_))
  }

  # Translate the scale before taking squares, preserving the integer lattice.
  width <- (as.double(max_val) - min_val) * n_items
  effective_n <- as.double(n_obs) * n_items
  .assert_exact_integer(c(width, n_obs * width))
  bounds <- .mean_bounds(mean, m_prec, effective_n) + (round(mean) - min_val) * effective_n
  totals <- .integer_sequence(max(0, bounds[1]), min(n_obs * width, bounds[2]))
  if (!length(totals)) return(c(NA_real_, NA_real_))
  if (width == 0) return(c(0, 0))

  # A minimum-variance sample uses adjacent lattice points. A maximum uses
  # the endpoints with at most one interior response. Centre each expression
  # on its exact mean to avoid subtracting nearly equal sums of squares.
  k <- totals %% n_obs
  minimum_variance <- k * (n_obs - k) / n_obs / (n_obs - 1) / n_items^2
  high_count <- floor(totals / width)
  remainder <- totals - high_count * width
  interior_count <- as.numeric(remainder > 0)
  low_count <- n_obs - high_count - interior_count
  exact_mean <- totals / n_obs
  maximum_variance <- (high_count * (width - exact_mean)^2 +
    low_count * exact_mean^2 + interior_count * (remainder - exact_mean)^2) /
    (n_obs - 1) / n_items^2
  limits <- c(sqrt(min(minimum_variance)), sqrt(max(maximum_variance)))
  if (any(!is.finite(limits))) {
    if (!quiet) warning("Error in calculating range of possible standard deviations.")
    return(c(NA_real_, NA_real_))
  }
  c(round_down(limits[1], sd_prec), round_up(limits[2], sd_prec))
}

#' Boundary test for standard deviation
#'
#' This function tests whether a given standard deviation is within the range that is
#' theoretically possible for a given sample size and mean, assuming responses are bounded
#' by a minimum and maximum scale value. It provides a simple TRUE/FALSE
#' check. Note that SDs within this range may still be impossible due to their granularity,
#' so use `GRIMMER_test()` to check the arithmetic conditions as well.
#'
#' @inheritParams set_parameters
#' @param quiet Suppress warnings.
#' @param return_range (Optional) If `TRUE`, the function returns a numeric vector with the SD possible range.
#'
#' @return Logical `TRUE` if the standard deviation is within the possible
#'   range, and `FALSE` otherwise, unless `return_range`, in which case a
#'   numeric vector with the lower and upper bounds of the possible SD range is returned.
#'   If the range is undefined, `return_range = TRUE` returns two numeric `NA` values.
#'   Scale endpoints must be integers; multi-item averages have spacing `1 / n_items`.
#' @export
#'
#' @examples
#'
#' # For a 7-point scale with N = 20 and Mean = 4, an SD of 1.5 is within the possible range
#' boundary_test(sd = 1.5, n_obs = 20, mean = 4, min_val = 1, max_val = 7)
#' # but an SD of 3.5 is not possible
#' boundary_test(sd = 3.5, n_obs = 20, mean = 4, min_val = 1, max_val = 7)

boundary_test <- function(sd, n_obs, mean, min_val, max_val,
                          m_prec = NULL, sd_prec = NULL, n_items = 1,
                          return_range = FALSE, quiet = FALSE) {
  assert_number(sd, lower = 0, finite = TRUE)
  assert_count(n_obs, positive = TRUE)
  assert_number(mean, finite = TRUE)
  assert_int(min_val)
  assert_int(max_val, lower = min_val)
  assert_count(n_items, positive = TRUE)
  assert_flag(return_range)
  assert_flag(quiet)
  if (is.null(m_prec)) m_prec <- .infer_prec(mean)
  if (is.null(sd_prec)) sd_prec <- .infer_prec(sd)
  .assert_reported(mean, m_prec, "mean")
  .assert_reported(sd, sd_prec, "sd")

  if (mean < min_val || mean > max_val) {
    if (!quiet) warning("The mean is outside the possible scale range (min_val to max_val).")
    return(if (return_range) c(NA_real_, NA_real_) else FALSE)
  }
  # Internal calls suppress the low-information granularity warning; failures
  # still receive a public diagnostic unless the caller requests quiet output.
  sd_range <- .sd_limits(n_obs, mean, min_val, max_val, m_prec, sd_prec,
                         n_items, quiet = TRUE)
  if (anyNA(sd_range) && !quiet) warning("No SD range is defined for the supplied mean and sample size.")
  if (return_range) return(sd_range)
  if (anyNA(sd_range)) return(FALSE)
  reported <- round(sd, sd_prec)
  reported >= sd_range[1] && reported <= sd_range[2]
}

#' GRIMMER test for standard deviation
#'
#' This function tests whether a given standard deviation (with a specific precision)
#' can result from a sample of a given size based on integer responses to one or more
#' items. The test was first proposed by Anaya (2016, \doi{10.7287/peerj.preprints.2400v1}); here, the algorithm
#' developed by [Allard (2018)](https://aurelienallard.netlify.app/post/anaytic-grimmer-possibility-standard-deviations/) is used,
#' extended by Aurélien Allard to support multi-item scales.
#'
#' @inheritParams set_parameters
#' @param min_val (Optional) Scale minimum. If provided alongside max_val, the function checks whether the SD is consistent with that range.
#' @param max_val (Optional) Scale maximum.
#' @param return_values A logical value, ignored if `return_list = TRUE`.
#'   If `TRUE`, return the unrounded SDs within the tested rounding interval
#'   that satisfy the GRIMMER arithmetic conditions. Otherwise return a logical verdict.
#' @param return_list If `TRUE`, return a list with logical `passed` and numeric
#'   `values` components, irrespective of `return_values`.
#' @param quiet Suppress warnings.
#'
#' @details
#' GRIMMER compatibility is a necessary condition for a sample to exist, not
#' proof that a sample exists. The integer, parity, and minimum-variance
#' conditions on sums of squares can pass even when no sample produces the
#' reported statistics.
#' Optional scale bounds add a range check but do not make the test sufficient.
#' For example, two integer observations on a scale from 0 to 4 cannot have
#' mean 2 and SD 2.0, although these statistics pass GRIMMER.
#'
#' Both endpoints of each reporting interval are accepted to accommodate
#' different conventions for rounding ties. A reported SD of zero therefore
#' also includes small positive SDs that round to zero.
#'
#' R drops trailing zeros, so a mean reported as 3.40 needs `m_prec = 2`. Otherwise, it is
#' treated as 3.4, which covers all exact means from 3.35 to 3.45, so that impossible SDs
#' are more likely to pass.
#'
#' @return A logical scalar by default. With `return_values = TRUE`, a numeric
#'   vector of compatible unrounded SDs; an empty vector always means failure.
#'   With `return_list = TRUE`, a list with `passed` and `values` components.
#'   Candidate values satisfy the screening conditions and need not correspond
#'   to actual samples. Requests requiring more than one million candidates
#'   to be enumerated, or inputs beyond reliable integer arithmetic, stop
#'   with an informative error.
#' @export
#'
#' @examples
#' # A sample of 18 integers with mean 3.44 cannot have an SD of 2.47.
#' GRIMMER_test(mean = 3.44, sd = 2.47, n_obs = 18)
#'
#' # Get a detailed list containing both the logical result and any possible values
#' GRIMMER_test(mean = 3.5, sd = 1.21, n_obs = 10, return_list = TRUE)
#'
#' @references
#' \insertRef{anaya2016grimmer}{rsprite2}
#' \insertRef{allard2018grimmer}{rsprite2}

GRIMMER_test <- function(mean, sd, n_obs, m_prec = NULL, sd_prec = NULL,
                         n_items = 1, min_val = NULL, max_val = NULL,
                         return_values = FALSE, return_list = FALSE, quiet = FALSE) {
  assert_number(mean, finite = TRUE)
  assert_number(sd, lower = 0, finite = TRUE)
  assert_count(n_obs, positive = TRUE)
  assert_count(n_items, positive = TRUE)
  assert_int(min_val, null.ok = TRUE)
  assert_int(max_val, null.ok = TRUE)
  if (xor(is.null(min_val), is.null(max_val))) stop("Supply both `min_val` and `max_val`, or neither.")
  if (!is.null(min_val)) assert_int(max_val, lower = min_val)
  assert_flag(return_values)
  assert_flag(return_list)
  assert_flag(quiet)
  supplied_m_prec <- m_prec
  if (is.null(m_prec)) m_prec <- .infer_prec(mean)
  if (is.null(sd_prec)) sd_prec <- .infer_prec(sd)
  .assert_reported(mean, m_prec, "mean")
  .assert_reported(sd, sd_prec, "sd")

  result <- function(passed, values = numeric(0)) {
    if (return_list) return(list(passed = passed, values = values))
    if (return_values) return(values)
    passed
  }
  if (n_obs == 1) {
    if (!quiet) warning("With a single observation, SD is undefined. Returning FALSE.")
    return(result(FALSE))
  }
  # Pass on whether the precision was supplied, for the warning about dropped trailing zeros
  if (!GRIM_test(mean, n_obs, supplied_m_prec, n_items, quiet = quiet)) {
    if (!quiet) warning("GRIM test failed - so GRIMMER also fails.")
    return(result(FALSE))
  }
  if (!is.null(min_val) && !boundary_test(sd, n_obs, mean, min_val, max_val,
                                        m_prec, sd_prec, n_items, quiet = TRUE)) {
    return(result(FALSE))
  }

  # Subtract an integer response offset before computing sums of squares.
  # Integer translation preserves the parity constraint and avoids cancellation
  # when the input scale has a large offset.
  bounds <- .mean_bounds(mean, m_prec, as.double(n_obs) * n_items)
  totals <- .integer_sequence(bounds[1], bounds[2])
  half_sd <- 0.5 * 10^-sd_prec
  lower_sd <- max(0, sd - half_sd)
  upper_sd <- sd + half_sd
  lower_ss <- (n_obs - 1) * (lower_sd * n_items)^2
  upper_ss <- (n_obs - 1) * (upper_sd * n_items)^2
  .assert_exact_integer(c(lower_ss, upper_ss))
  values <- list()
  candidate_count <- 0
  for (total in totals) {
    # At fixed total, adjacent integer item sums minimise the centred
    # sum of squares. Every other sum differs by an even integer, since
    # x^2 and x have the same parity. Work with that difference to avoid
    # cancellation when the variance is small.
    k <- total %% n_obs
    minimum <- k * (n_obs - k) / n_obs
    tolerance <- 8 * .Machine$double.eps * max(minimum, upper_ss)
    lower <- 2 * max(0, ceiling((lower_ss - minimum - tolerance) / 2))
    upper <- 2 * floor((upper_ss - minimum + tolerance) / 2)
    if (lower > upper) next
    candidate_sd <- function(excess) sqrt((minimum + excess) / (n_obs - 1)) / n_items
    # The outward tolerance can admit a neighbour just below the interval.
    while (lower <= upper && candidate_sd(lower) < lower_sd &&
           !.rounding_compatible(candidate_sd(lower), sd, sd_prec)) {
      lower <- lower + 2
    }
    if (lower > upper || !.rounding_compatible(candidate_sd(lower), sd, sd_prec)) next
    if (!return_values && !return_list) return(result(TRUE))
    candidate_count <- candidate_count + floor((upper - lower) / 2) + 1
    .assert_candidate_count(candidate_count)
    candidates <- candidate_sd(.integer_sequence(lower, upper, by = 2))
    matches <- .rounding_compatible(candidates, sd, sd_prec)
    values[[length(values) + 1L]] <- candidates[matches]
  }
  values <- sort(unique(as.numeric(unlist(values, use.names = FALSE))))
  result(length(values) > 0, values)
}
