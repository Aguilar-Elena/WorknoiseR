\name{read_noise_csv}
\alias{read_noise_csv}
\alias{numeric_flexible}
\title{Flexible import helpers / Herramientas de importación flexible}
\usage{
read_noise_csv(path)

numeric_flexible(x)
}
\arguments{
  \item{path}{Path to a CSV file.}
  \item{x}{Atomic vector, one-column data frame or list-column to convert.}
}
\value{A data frame or numeric vector.}
\description{Helpers for common Spanish/international CSV conventions and heterogeneous numeric columns. / Herramientas para formatos CSV habituales en España e internacionales y columnas numéricas heterogéneas.}
\examples{
numeric_flexible(c("83,5", "86.2"))
path <- tempfile(fileext = ".csv")
writeLines(c("duration_h;level_db", "4;83,5"), path)
read_noise_csv(path)
unlink(path)
}
