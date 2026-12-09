\docType{data}
\name{QQQ}
\alias{QQQ}
\title{QQQ daily prices}
\format{
An xts object with 485 rows, one per trading day from December 31, 2024
  to December 7, 2026, and 6 columns:
\describe{
  \item{QQQ.Open}{opening price.}
  \item{QQQ.High}{highest price of the day.}
  \item{QQQ.Low}{lowest price of the day.}
  \item{QQQ.Close}{closing price.}
  \item{QQQ.Volume}{number of shares traded.}
  \item{QQQ.Adjusted}{closing price adjusted for dividends and splits.}
}
}
\source{
Yahoo Finance, \url{https://finance.yahoo.com/quote/QQQ}
}
\usage{
QQQ
}
\description{
Daily prices of the Invesco QQQ Trust (ticker QQQ), an exchange traded fund that
tracks the Nasdaq-100 index, downloaded from Yahoo Finance with
\code{quantmod::getSymbols}. Used in the examples and demos.
}
\examples{
data(QQQ)
head(QQQ)
plot(QQQ[, 'QQQ.Adjusted'], main='QQQ')
}
\seealso{
\code{\link{SPY}}, \code{\link{GLD}}
}
\keyword{datasets}
