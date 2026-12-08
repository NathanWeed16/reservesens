#' Plot actual and derivative-predicted reserve changes
#'
#' For each requested percentage, perturbs one observed incremental claim and
#' plots the recalculated total-reserve change beside the local derivative
#' prediction and relative approximation error.
#'
#' @param cumulative_triangle A cumulative claims triangle.
#' @param claim_accident_year Row index of the claim to perturb.
#' @param claim_development_year Column index of the claim to perturb.
#' @param change_percentages Finite percentages of the original claim amount.
#' @param file Optional filename for a PNG image.
#' @return Invisibly returns a data frame of actual changes, predictions, and
#'   errors.
#' @examples
#' \dontrun{
#' data("RAA", package = "ChainLadder")
#' plot_reserve_change_approximation(RAA, 2, 3)
#' }
#' @export
#
plot_reserve_change_approximation <- function(
    cumulative_triangle,
    claim_accident_year,
    claim_development_year,
    change_percentages = seq(-80, 80, by = 10),
    file = NULL) {
  if (!is.numeric(change_percentages) || length(change_percentages) == 0L ||
      any(!is.finite(change_percentages))) {
    stop("`change_percentages` must be a non-empty finite numeric vector.",
         call. = FALSE)
  }

  incremental <- cumulative_to_incremental(cumulative_triangle)
  validate_index <- function(index, upper_limit, name) {
    if (!is.numeric(index) || length(index) != 1L || is.na(index) ||
        !is.finite(index) || index != as.integer(index) ||
        index < 1L || index > upper_limit) {
      stop(sprintf("`%s` must be a valid integer cell index.", name), call. = FALSE)
    }
    as.integer(index)
  }
  claim_accident_year <- validate_index(
    claim_accident_year, nrow(incremental), "claim_accident_year"
  )
  claim_development_year <- validate_index(
    claim_development_year, ncol(incremental), "claim_development_year"
  )

  original_claim <- incremental[claim_accident_year, claim_development_year]
  if (is.na(original_claim)) {
    stop("The selected claim cell is unobserved (NA).", call. = FALSE)
  }
  if (original_claim == 0) {
    stop(
      "A percentage perturbation needs a non-zero original claim; use additive deltas instead.",
      call. = FALSE
    )
  }

  # Refit reserves for every perturbation and compare with the local derivative
  # prediction calculated at the original triangle.
  changes <- lapply(change_percentages, function(percent) {
    delta <- original_claim * percent / 100
    result <- finite_reserve_change(
      cumulative_triangle,
      claim_accident_year,
      claim_development_year,
      delta
    )
    actual <- result$total$actual_change
    predicted <- result$total$predicted_change
    error <- actual - predicted
    relative_error <- if (actual == 0) {
      NA_real_
    } else {
      100 * abs(error) / abs(actual)
    }

    data.frame(
      change_percent = percent,
      delta = delta,
      actual_total_change = actual,
      predicted_total_change = predicted,
      approximation_error = error,
      relative_error_percent = relative_error
    )
  })
  results <- do.call(rbind, changes)

  if (!is.null(file)) {
    grDevices::png(filename = file, width = 1400, height = 700, res = 140)
    on.exit(grDevices::dev.off(), add = TRUE)
  }

  old_par <- graphics::par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3.5, 1))
  on.exit(graphics::par(old_par), add = TRUE)

  # Panel 1: the derivative prediction is linear in delta; the recalculated
  # reserve change can curve away from it as the perturbation grows.
  y_range <- range(
    results$actual_total_change,
    results$predicted_total_change,
    finite = TRUE
  )
  graphics::plot(
    results$change_percent,
    results$actual_total_change,
    type = "b",
    pch = 16,
    col = "#2166AC",
    ylim = y_range,
    xlab = "Change to claim (% of original amount)",
    ylab = "Total reserve change",
    main = "Actual change and derivative prediction"
  )
  graphics::lines(
    results$change_percent,
    results$predicted_total_change,
    type = "b",
    pch = 17,
    lty = 2,
    col = "#B2182B"
  )
  graphics::abline(h = 0, col = "grey65")
  graphics::legend(
    # Keep the legend in the empty upper-right region so it does not cover
    # the largest negative-claim perturbations in the upper-left.
    "topright",
    legend = c("Recalculated", "Derivative prediction"),
    col = c("#2166AC", "#B2182B"),
    pch = c(16, 17),
    lty = c(1, 2),
    bty = "n"
  )

  # Panel 2: zero change has zero actual change, so relative error is undefined
  # there and is intentionally omitted from this panel.
  graphics::plot(
    results$change_percent,
    results$relative_error_percent,
    type = "b",
    pch = 16,
    col = "#6A3D9A",
    xlab = "Change to claim (% of original amount)",
    ylab = "Absolute error (% of actual change)",
    main = "Relative approximation error"
  )
  graphics::abline(h = 0, col = "grey65")

  invisible(results)
}

