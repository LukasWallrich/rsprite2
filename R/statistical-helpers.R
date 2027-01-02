# Decimal precision of the displayed numeric value; trailing zeroes require an
# explicit precision because R numeric scalars do not retain them.
.infer_prec <- function(x) {
  assert_number(x, finite = TRUE)
  value <- format(abs(x), scientific = FALSE, digits = 15, trim = TRUE, decimal.mark = ".")
  if (!grepl(".", value, fixed = TRUE)) return(0L)
  nchar(sub("^[^.]*\\.", "", value))
}

# A fixed absolute tolerance can span several reporting intervals.
.rounding_compatible <- function(actual, reported, precision) {
  error <- 4 * .Machine$double.eps * pmax(abs(actual), abs(reported))
  abs(actual - reported) <= 0.5 * 10^-precision + error
}

# All three screens need the same inclusive integer totals. Centre near
# zero before multiplying so the tolerance does not grow with scale offset.
.mean_bounds <- function(mean, precision, effective_n) {
  fraction <- round(mean - round(mean), precision)
  half <- 0.5 * 10^-precision
  error <- 4 * .Machine$double.eps * (abs(fraction) + half)
  c(ceiling((fraction - half - error) * effective_n),
    floor((fraction + half + error) * effective_n))
}

.assert_reported <- function(x, precision, name) {
  assert_count(precision)
  if (precision > 308) {
    stop("`", name, "` precision must be at most 308 decimal places.", call. = FALSE)
  }
  if (abs(x - round(x, precision)) > 4 * abs(x) * .Machine$double.eps) {
    stop("`", name, "` has more decimal places than its specified precision.", call. = FALSE)
  }
}

.assert_exact_integer <- function(x) {
  if (any(!is.finite(x) | abs(x) > 2^52)) {
    stop("The requested statistics exceed reliable integer arithmetic; reduce the scale or sample size.", call. = FALSE)
  }
}

.integer_sequence <- function(lower, upper, by = 1) {
  if (lower > upper) return(numeric(0))
  .assert_candidate_count(floor((upper - lower) / by) + 1)
  seq(lower, upper, by = by)
}

.assert_candidate_count <- function(count) {
  if (!is.finite(count) || count > 1e6) {
    stop("More than one million candidates would need enumeration; increase the reported precision or request a logical GRIM result.", call. = FALSE)
  }
}
