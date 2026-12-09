\docType{data}
\name{SPY}
\alias{SPY}
\title{SPY daily prices}
\format{
An xts object with 485 rows, one per trading day from December 31, 2024
  to December 7, 2026, and 6 columns:
\describe{
  \item{SPY.Open}{opening price.}
  \item{SPY.High}{highest price of the day.}
  \item{SPY.Low}{lowest price of the day.}
  \item{SPY.Close}{closing price.}
  \item{SPY.Volume}{number of shares traded.}
  \item{SPY.Adjusted}{closing price adjusted for dividends and splits.}
}
}
\source{
Yahoo Finance, \url{https://finance.yahoo.com/quote/SPY}
}
\usage{
SPY
}
\description{
Daily prices of the SPDR S&P 500 ETF (ticker SPY), an exchange traded fund that
tracks the S&P 500 index, downloaded from Yahoo Finance with
\code{quantmod::getSymbols}. Used in the examples and demos.
}
\examples{
data(SPY)
head(SPY)
plot(SPY[, 'SPY.Adjusted'], main='SPY')
}
\seealso{
\code{\link{QQQ}}, \code{\link{GLD}}
}
\keyword{datasets}
