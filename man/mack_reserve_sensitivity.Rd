\name{mack_reserve_sensitivity}
\alias{mack_reserve_sensitivity}
\title{Calculate Analytical Mack Reserve Sensitivities}
\usage{
mack_reserve_sensitivity(cumulative_triangle)
}
\arguments{
\item{cumulative_triangle}{A numeric square cumulative triangle. Observed cells
must form the standard upper-left pattern; unobserved cells are \code{NA}.}
}
\value{
A list with \code{total_reserve}, an n-by-n matrix of total-reserve
derivatives; \code{accident_year_sensitivity}, an n-by-n-by-n array whose
third dimension indexes the reserve accident year; and \code{development_factors},
the estimated volume-weighted link ratios. Derivatives are with respect to
observed incremental claims.
}
\description{
Calculates analytical derivatives of each Mack chain-ladder accident-year
reserve and the total reserve with respect to each observed incremental claim.
}
\details{
Rows index the claim accident year and columns index the claim development
period. Unobserved claim cells have \code{NA} sensitivity. The input must be a
square triangle with finite observed values and nonzero link-factor
denominators.
}
