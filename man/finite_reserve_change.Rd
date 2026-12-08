\name{finite_reserve_change}
\alias{finite_reserve_change}
\title{Recalculate Reserves after Changing One Incremental Claim}
\usage{
finite_reserve_change(
  cumulative_triangle,
  claim_accident_year,
  claim_development_year,
  delta
)
}
\arguments{
\item{cumulative_triangle}{A square cumulative triangle with the standard
upper-left observed pattern.}
\item{claim_accident_year}{Row index of the incremental claim to change.}
\item{claim_development_year}{Column index of the incremental claim to change.}
\item{delta}{Finite additive change to the selected claim.}
}
\value{
A list containing the claim-change details, a data frame of actual and
derivative-predicted changes by reserve accident year, and a one-row data frame
with the same quantities for the total reserve. Approximation error is actual
minus predicted change.
}
\description{
Changes one observed incremental claim, reconstructs the cumulative triangle,
and refits development factors to calculate the actual finite reserve change.
The derivative at the original triangle supplies a first-order prediction.
}
