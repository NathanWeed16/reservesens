#' Plot reserve sensitivities as a 3-D bar chart
#'
#' Uses `plot3D::hist3D()` to display each observed claim cell as a bar.
#' Positive and negative sensitivities extend above and below zero.
#'
#' @param sensitivity Result returned by [mack_reserve_sensitivity()].
#' @param reserve_accident_year Optional accident-year index. If `NULL`, plot
#'   total reserve sensitivity.
#' @param file Optional filename for a PNG image.
#' @param theta,phi Viewing angles passed to `plot3D::hist3D()`.
#' @return Invisibly returns the derivative matrix that was plotted.
#' @examples
#' \dontrun{
#' triangle <- matrix(c(100, 150, 180, 120, 170, NA, 150, NA, NA),
#'                    nrow = 3, byrow = TRUE)
#' fit <- mack_reserve_sensitivity(triangle)
#' plot_mack_sensitivity_3d(fit)
#' }
#' @export
#
# This uses plot3D::hist3D to show each observed claim cell as a bar. Positive
# bars extend above zero, negative bars extend below zero, and unobserved
# triangle cells remain blank.
# The x and y axes identify the claim's accident and development years. The
# bar height and diverging color both show the derivative's sign and size.
#
plot_mack_sensitivity_3d <- function(
    sensitivity,
    reserve_accident_year = NULL,
    file = NULL,
    theta = 45,
    phi = 25) {
  if (!requireNamespace("plot3D", quietly = TRUE)) {
    stop(
      "Package `plot3D` is required. Install it with install.packages('plot3D').",
      call. = FALSE
    )
  }

  if (!is.list(sensitivity) ||
      is.null(sensitivity$total_reserve) ||
      is.null(sensitivity$accident_year_sensitivity)) {
    stop(
      "`sensitivity` must be returned by mack_reserve_sensitivity().",
      call. = FALSE
    )
  }

  if (is.null(reserve_accident_year)) {
    derivative <- sensitivity$total_reserve
    plot_title <- "Impact on total reserve"
  } else {
    if (!is.numeric(reserve_accident_year) ||
        length(reserve_accident_year) != 1L ||
        is.na(reserve_accident_year) ||
        reserve_accident_year < 1L ||
        reserve_accident_year > dim(sensitivity$accident_year_sensitivity)[3L] ||
        reserve_accident_year != as.integer(reserve_accident_year)) {
      stop("`reserve_accident_year` must be a valid single year index.", call. = FALSE)
    }
    derivative <- sensitivity$accident_year_sensitivity[, , reserve_accident_year]
    plot_title <- sprintf(
      "Impact on reserve for accident year %s",
      reserve_accident_year
    )
  }

  if (!is.matrix(derivative) || all(is.na(derivative))) {
    stop("`sensitivity` does not contain a plottable derivative matrix.", call. = FALSE)
  }

  finite_values <- derivative[is.finite(derivative)]
  if (any(!is.finite(derivative) & !is.na(derivative))) {
    stop("The derivative matrix may contain finite values or NA only.", call. = FALSE)
  }
  if (length(finite_values) == 0L) {
    stop("The derivative matrix has no finite values to plot.", call. = FALSE)
  }

  value_range <- range(c(0, finite_values))
  if (diff(value_range) == 0) {
    value_range <- value_range + c(-0.5, 0.5)
  }
  colors <- grDevices::colorRampPalette(
    c("#2166AC", "#F7F7F7", "#B2182B")
  )(100)

  if (!is.null(file)) {
    grDevices::png(filename = file, width = 1400, height = 1000, res = 150)
    on.exit(grDevices::dev.off(), add = TRUE)
  }

  plot3D::hist3D(
    x = seq_len(nrow(derivative)),
    y = seq_len(ncol(derivative)),
    z = derivative,
    colvar = derivative,
    col = colors,
    clim = value_range,
    zlim = value_range,
    zmin = 0,
    colkey = TRUE,
    clab = "d reserve / d claim",
    border = "grey30",
    space = 0.12,
    theta = theta,
    phi = phi,
    scale = FALSE,
    xlab = "Claim accident year",
    ylab = "Claim development year",
    zlab = "Reserve sensitivity",
    main = plot_title,
    ticktype = "detailed"
  )

  invisible(derivative)
}

