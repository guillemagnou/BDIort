\docType{data}
\name{GLD}
\alias{GLD}
\title{GLD daily prices}
\format{
An xts object with 485 rows, one per trading day from December 31, 2024
  to December 7, 2026, and 6 columns:
\describe{
  \item{GLD.Open}{opening price.}
  \item{GLD.High}{highest price of the day.}
  \item{GLD.Low}{lowest price of the day.}
  \item{GLD.Close}{closing price.}
  \item{GLD.Volume}{number of shares traded.}
  \item{GLD.Adjusted}{closing price adjusted for dividends and splits.}
}
}
\source{
Yahoo Finance, \url{https://finance.yahoo.com/quote/GLD}
}
\usage{
GLD
}
\description{
Daily prices of the SPDR Gold Shares (ticker GLD), an exchange traded fund that
tracks the price of gold, downloaded from Yahoo Finance with
\code{quantmod::getSymbols}. Used in the examples and demos.
}
\examples{
data(GLD)
head(GLD)
plot(GLD[, 'GLD.Adjusted'], main='GLD')
}
\seealso{
\code{\link{SPY}}, \code{\link{QQQ}}
}
\keyword{datasets}
