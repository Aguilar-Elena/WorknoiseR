\name{db_add}\alias{db_add}\title{Energetic sum of sound levels / Suma energética de niveles sonoros}\usage{db_add(x, na.rm = FALSE)}\arguments{\item{x}{Numeric levels in dB.}\item{na.rm}{Remove non-finite values before calculation.}}\value{Combined level in dB.}\description{Computes an energetically correct logarithmic sum. / Calcula una suma logarítmica energéticamente correcta.}
\examples{
db_add(c(80, 80))
}
