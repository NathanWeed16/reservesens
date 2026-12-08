\name{cumulative_to_incremental}
\alias{cumulative_to_incremental}
\alias{incremental_to_cumulative}
\title{Convert Between Cumulative and Incremental Claims Triangles}
\usage{
cumulative_to_incremental(triangle)

incremental_to_cumulative(triangle)
}
\arguments{
\item{triangle}{A numeric matrix or data frame containing the triangle to
convert.}
}
\value{
A numeric matrix with the same dimensions and dimnames.
}
\description{
Rows represent accident years and columns represent development periods.
For cumulative input, the first development value is unchanged and later
increments are adjacent cumulative differences. For incremental input, each
cumulative value is the row-wise running sum. Missing values propagate across
the remainder of their row when converting increments to cumulative.
}
\examples{
cumulative <- matrix(c(100, 150, 120, NA), nrow = 2, byrow = TRUE)
cumulative_to_incremental(cumulative)
incremental <- matrix(c(100, 50, 120, NA), nrow = 2, byrow = TRUE)
incremental_to_cumulative(incremental)
}
