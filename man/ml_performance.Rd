\name{ml_performance}
\alias{ml_performance}
\title{Classification Performance of Machine Learning Predictions}
\usage{
ml_performance(d, pred, verbose = TRUE)
}
\arguments{
\item{d}{features object returned by \code{\link{ml_base}}
  (\code{IND.train} or \code{IND.test}), with the target in column \code{y}.}

\item{pred}{numeric vector of 0/1 predictions (1 = the price goes up),
  one per row of \code{d}. Apply a cut-off to probabilities or predicted
  returns before calling the function.}

\item{verbose}{logical. If \code{TRUE} (default), prints the summary to the console; use \code{FALSE} to only return the result.}
}
\value{
A list with elements \code{confusion} (confusion matrix, predicted vs
actual) and \code{metric} (named vector with accuracy, always-long
accuracy, edge over always-long, precision, recall, specificity, F1 score
and share of days predicted up).
}
\description{
Compares the predicted direction of the price with the actual direction
and prints the confusion matrix and the main classification metrics. For a
regression target, the actual direction is \code{y > 0}.
}
\examples{
data(SPY)
d=ml_base(SPY, lag=1, target='classification', split=0.8)
fit=glm(as.factor(y) ~ ., data=as.data.frame(d$IND.train), family=binomial)
p=predict(fit, as.data.frame(d$IND.test), type='response')
m=ml_performance(d$IND.test, ifelse(p > 0.5, 1, 0))
}
\seealso{
\code{\link{ml_base}}
}
