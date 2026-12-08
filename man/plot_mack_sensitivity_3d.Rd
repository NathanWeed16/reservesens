\name{plot_mack_sensitivity_3d}
\alias{plot_mack_sensitivity_3d}
\title{Plot Reserve Sensitivities as a 3-D Bar Chart}
\usage{
plot_mack_sensitivity_3d(
  sensitivity,
  reserve_accident_year = NULL,
  file = NULL,
  theta = 45,
  phi = 25
)
}
\arguments{
\item{sensitivity}{A result returned by \code{mack_reserve_sensitivity()}.}
\item{reserve_accident_year}{Optional reserve accident-year index. If \code{NULL},
the total-reserve sensitivity is plotted.}
\item{file}{Optional PNG filename.}
\item{theta, phi}{Viewing angles passed to \code{plot3D::hist3D()}.}
}
\value{
Invisibly returns the derivative matrix plotted.
}
\description{
Displays claim-level reserve derivatives as positive or negative bars. Requires
the optional \pkg{plot3D} package.
}
