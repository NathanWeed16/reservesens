\name{reservesens-package}
\alias{reservesens-package}
\alias{reservesens}
\docType{package}
\title{Sensitivity Analysis for Mack Chain-Ladder Reserves}
\description{
Tools to convert cumulative loss triangles, calculate analytical derivatives
of Mack chain-ladder reserve estimates with respect to individual incremental
claims, recalculate reserves after finite claim changes, and visualize the
results.
}
\details{
The analytical impact formulas are generalized from Avanzi, Lavender, Taylor
et al. (2024), \emph{On the impact of outliers in loss reserving}, European
Actuarial Journal, 14, 257--296. The package accepts square cumulative
triangles with the standard upper-left observed pattern.

The core calculations use base R. The 3-D sensitivity plot uses the optional
\pkg{plot3D} package.
}
\references{
Avanzi, B., Lavender, M., Taylor, G., et al. (2024). On the impact of outliers
in loss reserving. European Actuarial Journal, 14, 257--296.
\doi{10.1007/s13385-023-00356-2}
}
\seealso{
\code{\link{cumulative_to_incremental}},
\code{\link{mack_reserve_sensitivity}},
\code{\link{finite_reserve_change}}
}
