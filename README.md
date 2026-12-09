# BDIort <img src="man/figures/logo.png" align="right" height="139" alt="BDIort logo" />

**Trading strategies, backtesting and machine learning for teaching.**

BDIort is the R package of the course **Big Data en Inversiones** (Big Data in Investments)
at **Universidad ORT Uruguay**. Students use it to go from raw prices to a backtested
strategy in a few lines of code. It covers technical indicators, trading signals,
single-asset and portfolio backtests with realistic costs, and machine learning models
evaluated on train and test data.

## What it does

- **Technical indicators:** about 26 indicators built on [TTR](https://CRAN.R-project.org/package=TTR),
  such as moving averages, RSI, MACD, Bollinger bands and SAR, with `indicators()`.
- **Signals and strategies:** turn indicators into buy and sell signals with `signal()`,
  and combine one or more assets into long, short or neutral positions with `strategy()`.
  Use `new_signal()` and `new_strategy()` for your own rules or for a buy & hold benchmark.
- **Backtesting:** run a single asset or a portfolio with `backtesting()`. It handles
  commissions as a percentage of the traded amount, interest on cash, advisory fees and
  position limits per asset.
- **Results:** analyze the backtest with `get_trades()` (including MAE, MFE and duration),
  `get_performance()`, `get_account()`, `get_portfolio()`, `get_drawdown()` and
  `get_relativeperformance()`.
- **Machine learning:** build train and test sets from technical indicators with
  `ml_base()`, then measure a model against always long with `ml_performance()`.
  Any model works: linear and logistic regression, trees, random forests or boosting.
- **Dashboards:** explore the results in the browser with `dashboard_bkt()` and
  `dashboard_ml()`, in English or Spanish (`lang = "es"`).
- **Sample data:** daily prices of SPY, QQQ and GLD (2024-12-31 to 2026-12-07).

## Installation

Install the development version from GitHub:

```r
# install.packages("remotes")
remotes::install_github("guillemagnou/BDIort")
```

The dashboards and the machine learning demo use a few optional packages:

```r
install.packages(c("shiny", "bslib", "DT", "plotly", "ranger"))
```

## A technical strategy in a few lines

```r
library(BDIort)
library(quantmod)
data(SPY); data(QQQ)

# 1. indicators and signals
rsi <- signal(indicators(SPY, "RSI"), m = c(30, 70))
sma <- signal(indicators(QQQ, "SMA", n = 10))

# 2. the strategy and a buy & hold benchmark
st <- strategy(rsi, sma, start = "neutral", longonly = TRUE)
bh <- strategy(new_signal(Ad(SPY)), new_signal(Ad(QQQ)))

# 3. backtest: commission of 0.1% of the traded amount, 2.5% on cash, 1% advisory fee
a4 <- backtesting(st, initEq = 10000, interest = 0.025, transaction.fee = 0.001,
                  advisory.fee = 0.01, max.position = c(0.5, 0.5),
                  name = "Portfolio", trace = FALSE)
b4 <- backtesting(bh, initEq = 10000, interest = 0.025, transaction.fee = 0.001,
                  advisory.fee = 0.01, max.position = c(0.5, 0.5),
                  name = "Benchmark", trace = FALSE)

# 4. results
get_performance(a4, b4, rf = 0.025)
trades <- get_trades(a4)
dashboard_bkt(a4, b4)
```

![Backtest dashboard](images/dashboard_bkt.png)

## Machine learning on train and test

```r
library(ranger)

x1 <- ml_base(SPY, lag = 1)          # indicators + next-day return, split 80/20
rf <- ranger(y ~ ., data = x1$IND.train, seed = 99)

p.train <- predictions(predict(rf, data = x1$IND.train))
p.test  <- predictions(predict(rf, data = x1$IND.test))

ml_performance(x1$IND.test, ifelse(p.test < 0, 0, 1))

dashboard_ml(x1, p.train, p.test, model = "Random forest", threshold = 0,
             initEq = 10000, interest = 0.025, transaction.fee = 0.001,
             advisory.fee = 0.01)
```

The ML dashboard shows the confusion matrix and the metrics on train and test. It also
backtests the model against always long. You can move the decision threshold and watch
every result change. For a portfolio, pass a list with one `ml_base()` per asset and a
matrix of predictions with one column per asset.

![Machine learning dashboard](images/dashboard_ml.png)

## Demos

```r
demo("Demo", package = "BDIort")     # technical strategy on SPY and QQQ vs buy & hold
demo("DemoML", package = "BDIort")   # random forest on SPY, train and test
```

## About the course

*Big Data en Inversiones* is taught at Universidad ORT Uruguay by Guillermo Magnou.
In about 20 workshops, students build technical strategies on single assets, then on
portfolios, and finally machine learning models. Every workshop is backtested with the
same tools, so the results are always comparable.

## License

GPL (>= 2)
