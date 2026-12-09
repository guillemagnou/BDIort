#########################################################
#########################################################
#                                                       #
# Big Data Investments - Universidad ORT Uruguay        #
#                                                       #
# Author: Guillermo Magnou                              #
#                                                       #
# Date: Dec 2026.                                       #
#                                                       #
#########################################################
#########################################################

# Machine learning strategy on SPY: a random forest predicts the next
# day return, the prediction is turned into a long/neutral position and
# backtested on train, test and the whole period.

library(BDIort)
library(quantmod)

# the dashboard at the end needs these packages (they are only suggested by BDIort)
pkgs = c('shiny', 'bslib', 'DT', 'plotly')
missing.pkgs = pkgs[!sapply(pkgs, requireNamespace, quietly = TRUE)]
if (length(missing.pkgs) > 0) {
  stop("this demo needs: install.packages(c(", paste0("'", missing.pkgs, "'", collapse = ", "), "))")
}

if (!requireNamespace('ranger', quietly = TRUE)) {
  stop("this demo needs the 'ranger' package: install.packages('ranger')")
}
library(ranger)                     # random forest

###########################################
# Import Data (sample data included in the package)

data(SPY)

###########################################
# Creation of technical indicators and separation of data into train and test

x1=ml_base(SPY,lag=1)

#######################################################
# Machine Learning model to determine the signals

rf = ranger(y ~ ., data = x1$IND.train, seed = 99)
rf

# raw predictions (expected next day return)
pred.train=as.numeric(predictions(predict(rf, data=x1$IND.train)))
pred.test=as.numeric(predictions(predict(rf, data=x1$IND.test)))

###########################################
# Portfolio parameters

initEq=10000
interest=0.025
transaction.fee=0.001
advisory.fee=0.01
max.position=c(1)

###########################################
# Analysis of the results: metrics, backtest and predictions
# (the model is long when the prediction is >= threshold)

dashboard_ml(x1, pred.train, pred.test, model='Random forest', threshold=0,
             initEq=initEq, interest=interest, transaction.fee=transaction.fee,
             advisory.fee=advisory.fee, max.position=max.position)
