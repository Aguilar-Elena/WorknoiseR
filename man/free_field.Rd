\name{level_at_distance_free_field}
\alias{level_at_distance_free_field}
\alias{distance_for_level_free_field}
\title{Free-field propagation calculations / Cálculos de propagación en campo libre}
\usage{
level_at_distance_free_field(level_1m, distance_m)

distance_for_level_free_field(level_1m, target_level)
}
\arguments{
  \item{level_1m}{Source level specified at one metre.}
  \item{distance_m}{Distance from the source in metres.}
  \item{target_level}{Target sound level.}
}
\value{A numeric level or distance.}
\description{Simple point-source free-field propagation utilities. / Utilidades de propagación en campo libre para fuentes puntuales.}
\examples{
level_at_distance_free_field(100, 10)
distance_for_level_free_field(100, 80)
}
