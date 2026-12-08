\name{plot_reserve_change_approximation}
\alias{plot_reserve_change_approximation}
\title{Plot Actual and Derivative-Predicted Reserve Changes}
\usage{
plot_reserve_change_approximation(
  cumulative_triangle,
  claim_accident_year,
  claim_development_year,
  change_percentages = seq(-80, 80, by = 10),
  file = NULL
)
}
\arguments{
\item{cumulative_triangle}{A cumulative claims triangle.}
\item{claim_accident_year}{Row index of the claim to perturb.}
\item{claim_development_year}{Column index of the claim to perturb.}
\item{change_percentages}{Finite percentages of the original claim amount.}
\item{file}{Optional PNG filename.}
}
\value{
Invisibly returns a data frame containing actual and predicted reserve
changes, approximation errors, and relative errors.
}
\description{
Recalculates the total reserve over a sequence of finite perturbations and
plots the actual changes against the local derivative predictions.
}
