\name{saywa_koppen}
\alias{saywa_koppen}
\title{Clasificación climática de Köppen-Geiger}
\usage{
saywa_koppen(clima, lat = -10)
}
\arguments{
\item{clima}{data.frame con \code{tmed} (°C) y \code{pp} (mm/mes), de enero a diciembre.}
\item{lat}{Latitud, para saber qué meses son verano.}
}
\value{Lista con \code{codigo} y \code{nombre}.}
\description{Clasifica el clima con los criterios de Peel, Finlayson y McMahon (2007).}
