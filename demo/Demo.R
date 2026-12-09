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

# Technical analysis strategy on two assets (SPY and QQQ), compared
# with a buy & hold benchmark.

library(BDIort)
library(quantmod)

# the dashboard at the end needs these packages (they are only suggested by BDIort)
pkgs = c('shiny', 'bslib', 'DT', 'plotly')
missing.pkgs = pkgs[!sapply(pkgs, requireNamespace, quietly = TRUE)]
if (length(missing.pkgs) > 0) {
  stop("this demo needs: install.packages(c(", paste0("'", missing.pkgs, "'", collapse = ", "), "))")
}

###########################################
# Import Data (sample data included in the package)

data(SPY)
data(QQQ)

###########################################
# Creation of technical indicators and trading signals

# technical indicators
a1=indicators(SPY,'RSI') 
plot(a1)

a11=indicators(QQQ,'SMA',n=10) 
plot(a11)

# trading signals
a2=signal(a1,m=c(30,70))
plot(a2)

a21=signal(a11)
plot(a21)

# benchmark 
b2=new_signal(Ad(SPY))
b21=new_signal(Ad(QQQ))

###########################################
# Developing the trading strategy

a3=strategy(a2,a21,start='neutral',longonly=TRUE,delay=0) 
plot(a3) 

# benchmark (buy & hold)
b3=strategy(b2,b21)

###########################################
# Portfolio creation and backtesting

initEq=10000
interest=0.025
transaction.fee=0.001
advisory.fee=0.01
max.position=c(0.5,0.5)

a4=backtesting(a3,initEq,interest,transaction.fee,advisory.fee,max.position,name='Portfolio',trace=TRUE)
b4=backtesting(b3,initEq,interest,transaction.fee,advisory.fee,max.position,name='Benchmark',trace=TRUE)

###########################################
# Analysis of the results

dashboard_bkt(a4, b4)
