# Profile the analytical sensitivity function on a reproducible synthetic
# triangle. Profiling identifies where time is spent before code is optimized.
# Run after installing the package, for example:
#   Rscript reservesens/inst/benchmarks/profile_mack_sensitivity.R

if (!requireNamespace("reservesens", quietly = TRUE)) {
  stop("Install the reservesens package before running this profile.",
       call. = FALSE)
}

triangle_size <- 20L
repetitions <- 10L
profile_interval <- 0.01

# Generate positive increments and accumulate each row to create a standard
# upper-left cumulative triangle with a known shape.
set.seed(624)
incremental <- matrix(rexp(triangle_size^2, rate = 1 / 100),
                      nrow = triangle_size)
for (i in seq_len(triangle_size)) {
  observed <- seq_len(triangle_size - i + 1L)
  if (length(observed) < triangle_size) {
    incremental[i, (max(observed) + 1L):triangle_size] <- NA_real_
  }
}
cumulative_triangle <- reservesens::incremental_to_cumulative(incremental)

profile_file <- tempfile(fileext = ".out")
Rprof(profile_file, interval = profile_interval)
for (iteration in seq_len(repetitions)) {
  reservesens::mack_reserve_sensitivity(cumulative_triangle)
}
Rprof(NULL)

profile <- summaryRprof(profile_file, memory = "none")
cat("R version and attached package versions:\n")
print(utils::sessionInfo())
cat("\nTop functions by total sampled time:\n")
print(utils::head(profile$by.total, 15L))
cat(sprintf(
  "\nProfiled %d calls on a %d x %d triangle; sampling interval %.3f seconds.\n",
  repetitions, triangle_size, triangle_size, profile_interval
))

# Rprof is a sampling profiler: short functions may receive no samples, and
# this small run is diagnostic rather than a stable timing benchmark. Use the
# project runtime-comparison script for repeated timing across triangle sizes.
