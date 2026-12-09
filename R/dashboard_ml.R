################################################################################
# DASHBOARD OF MACHINE LEARNING RESULTS
#
# Read-only Shiny dashboard for the predictions of a model fitted on the
# output of ml_base(): one asset (a vector of predictions) or a portfolio
# (a matrix with one column per asset). Shares helpers with dashboard_bkt.R.
# Needs the suggested packages shiny, bslib, DT and plotly.
################################################################################

#' Dashboard of machine learning results
#'
#' Opens an interactive dashboard (a Shiny app in the browser) to explore the
#' predictions of a machine learning model: confusion matrix and metrics on
#' train and test (against always long), the backtest of the model against
#' always long on test, train or the whole period, and the predictions day by
#' day. The only control is the decision threshold: the model is long (1) when
#' the prediction is greater than or equal to the threshold and in cash (0)
#' otherwise.
#'
#' @param x output of \code{ml_base} for one asset, or a list with one
#'   \code{ml_base} output per asset for a portfolio. It can also be the path
#'   to an \code{.rds} file created with \code{save_dashboard_ml}.
#' @param pred.train,pred.test raw predictions of the model on
#'   \code{IND.train} and \code{IND.test} (expected return or probability).
#'   A vector for one asset; a matrix or \code{xts} with one column per asset
#'   for a portfolio, with the columns in the same order as \code{x} (or named
#'   as the elements of \code{x}). Predictions already coded as 0/1 also work,
#'   but then the threshold cannot be moved.
#' @param model optional name of the model, shown in the side panel.
#' @param threshold initial decision threshold.
#' @param initEq,interest,transaction.fee,advisory.fee,max.position
#'   portfolio parameters, as in \code{\link{backtesting}}. By default
#'   \code{max.position} splits the capital equally among the assets.
#' @param lang language of the dashboard: \code{"en"} (default) or \code{"es"}.
#' @param ... further arguments passed to \code{shiny::runApp}, for example
#'   \code{port} or \code{launch.browser}.
#' @param file path of the \code{.rds} file to create.
#'
#' @details The dashboard needs the packages 'shiny', 'bslib', 'DT' and
#'   'plotly'. \code{dashboard_ml} blocks the R session until the app is
#'   closed. The backtests are run with \code{new_strategy} and
#'   \code{backtesting}, and the metrics with \code{ml_performance}.
#'
#' @return \code{dashboard_ml} is called for its side effect and returns
#'   invisibly. \code{save_dashboard_ml} returns the file path invisibly.
#'
#' @seealso \code{\link{ml_base}}, \code{\link{ml_performance}},
#'   \code{\link{dashboard_bkt}}
#'
#' @examples
#' data(SPY)
#' x1 <- ml_base(SPY, lag = 1, verbose = FALSE)
#' m <- lm(y ~ ., data = as.data.frame(x1$IND.train))
#' p.train <- predict(m, as.data.frame(x1$IND.train))
#' p.test <- predict(m, as.data.frame(x1$IND.test))
#' f <- save_dashboard_ml(x1, p.train, p.test, file.path(tempdir(), "lm.rds"),
#'                        model = "Linear regression")
#' if (interactive()) {
#'   dashboard_ml(x1, p.train, p.test, model = "Linear regression")
#'   dashboard_ml(f, lang = "es")
#' }
#' @export
dashboard_ml <- function(x, pred.train = NULL, pred.test = NULL, model = "", threshold = 0,
                         initEq = 10000, interest = 0, transaction.fee = 0, advisory.fee = 0,
                         max.position = NULL, lang = "en", ...) {
  pk <- c("shiny", "bslib", "DT", "plotly")
  falta <- pk[!vapply(pk, requireNamespace, logical(1), quietly = TRUE)]
  if (length(falta))
    stop("dashboard_ml() needs the packages: ", paste(falta, collapse = ", "),
         ". Install them with install.packages(c(",
         paste0('"', falta, '"', collapse = ", "), "))", call. = FALSE)
  lang <- match.arg(lang, c("en", "es"))
  if (is.character(x)) {
    d <- readRDS(x)
    if (!is.list(d) || is.null(d$ml)) stop("use save_dashboard_ml() to create the file", call. = FALSE)
    d <- d$ml
  } else {
    d <- prep_ml(x, pred.train, pred.test, model, threshold, initEq, interest,
                 transaction.fee, advisory.fee, max.position)
  }
  shiny::runApp(app_ml(d, lang = lang), ...)
  invisible(NULL)
}

#' @rdname dashboard_ml
#' @export
save_dashboard_ml <- function(x, pred.train, pred.test, file = "ml.rds", model = "",
                              threshold = 0, initEq = 10000, interest = 0,
                              transaction.fee = 0, advisory.fee = 0, max.position = NULL) {
  d <- prep_ml(x, pred.train, pred.test, model, threshold, initEq, interest,
               transaction.fee, advisory.fee, max.position)
  saveRDS(list(ml = d), file)
  invisible(file)
}

# ------------------------------------------------------------------
# Input checks: everything becomes a list of assets
# ------------------------------------------------------------------

es_ml_base <- function(z) is.list(z) && all(c("x.train", "x.test", "IND.train", "IND.test") %in% names(z))

prep_ml <- function(x, pred.train, pred.test, model, threshold, initEq, interest,
                    transaction.fee, advisory.fee, max.position) {
  if (es_ml_base(x)) x <- list(x)
  if (!is.list(x) || !length(x) || !all(vapply(x, es_ml_base, logical(1))))
    stop("x must be the output of ml_base() or a list of ml_base() outputs", call. = FALSE)
  sym <- names(x)
  if (is.null(sym) || any(!nzchar(sym)))
    sym <- vapply(x, function(z) sub("\\..*$", "", colnames(z$x.train)[1]), character(1))
  sym <- make.unique(sym)
  names(x) <- sym
  n <- length(x)

  a_matriz <- function(p, nombre) {
    if (is.null(p)) stop(nombre, " is missing", call. = FALSE)
    if (is.factor(p)) p <- as.numeric(as.character(p))
    m <- if (is.null(dim(p))) matrix(as.numeric(p), ncol = 1) else as.matrix(zoo::coredata(p))
    if (ncol(m) != n)
      stop(nombre, " must have one column per asset (", n, ")", call. = FALSE)
    if (!is.null(colnames(m)) && all(sym %in% colnames(m))) m <- m[, sym, drop = FALSE]
    storage.mode(m) <- "numeric"
    m
  }
  ptr <- a_matriz(pred.train, "pred.train"); pte <- a_matriz(pred.test, "pred.test")
  for (i in seq_len(n)) {
    if (nrow(ptr) != nrow(x[[i]]$IND.train))
      stop("pred.train must have one row per row of IND.train (", sym[i], ")", call. = FALSE)
    if (nrow(pte) != nrow(x[[i]]$IND.test))
      stop("pred.test must have one row per row of IND.test (", sym[i], ")", call. = FALSE)
  }
  if (is.null(max.position)) max.position <- rep(1 / n, n)
  if (length(max.position) != n)
    stop("max.position must have one value per asset (", n, ")", call. = FALSE)
  list(base = x, sym = sym,
       pred.train = stats::setNames(lapply(seq_len(n), function(i) ptr[, i]), sym),
       pred.test  = stats::setNames(lapply(seq_len(n), function(i) pte[, i]), sym),
       model = model, threshold = threshold,
       param = list(initEq = initEq, interest = interest, transaction.fee = transaction.fee,
                    advisory.fee = advisory.fee, max.position = max.position))
}

# ------------------------------------------------------------------
# Texts (English by default, lang = "es" for Spanish)
# ------------------------------------------------------------------

TXT_ML <- list(
  en = list(
    app_title = "Machine learning results", course = "Big Data in Investments \u00b7 ORT",
    data = "Data", model = "Model", assets = "Assets", train = "Train", test = "Test",
    days = "days", params = "Portfolio parameters", param = "Parameter", value = "Value",
    init_eq = "Initial capital", interest = "Interest rate", fee = "Commission (% traded)",
    adv = "Advisory fee", maxpos = "Max. position",
    threshold = "Decision threshold",
    f_threshold = "Long (1) when the prediction is greater than or equal to the threshold; otherwise in cash (0).",
    binary = "The predictions already come as 0/1, so the threshold is fixed.",
    tab_model = "Model", tab_bkt = "Backtest", tab_pred = "Predictions",
    asset = "Asset",
    k_acc = "Test accuracy", k_edge = "Edge vs always long", k_prec = "Precision when saying Up",
    k_up = "Days the model invests", m_model = "Model", always_long = "Always long",
    h_cm = "Confusion matrix", real = "Actual", predicted = "Predicted", days_cm = "days",
    h_metrics = "Metrics: train vs test",
    f_metrics = "If test falls far below train, the model is overfitted.",
    h_mtable = "Metrics", measure = "Measure",
    period = "Period", p_test = "Test", p_train = "Train", p_all = "Train + test",
    k_eq = "Final equity", k_ret = "Annual return", k_sharpe = "Sharpe", k_dd = "Max drawdown",
    h_equity = "Equity: model vs always long", test_start = "test starts",
    h_dd = "Drop from previous peak", h_perf = "Performance and trades",
    perf_rows = NULL,
    y_equity = "Equity (USD)", y_dd = "Drop from peak",
    h_scatter = "Prediction vs actual return (test)",
    f_scatter = "Right of the threshold the model buys. Blue: it got the next move right.",
    h_ptime = "Prediction over time (test)", h_ptable = "Day by day (test)",
    hit = "Right direction", miss = "Wrong direction",
    y_real = "Actual forward return", x_pred = "Model prediction",
    y_pred = "Prediction", thr_l = "threshold",
    pt_cols = c("Date", "Prediction", "Actual return", "Position", "Right?"),
    yes = "yes", no = "no",
    metric_names = NULL,
    dt = NULL, locale = "en"
  ),
  es = list(
    app_title = "Resultados de machine learning", course = "Big Data en Inversiones \u00b7 ORT",
    data = "Datos", model = "Modelo", assets = "Activos", train = "Train", test = "Test",
    days = "d\u00edas", params = "Par\u00e1metros del portafolio", param = "Par\u00e1metro", value = "Valor",
    init_eq = "Capital inicial", interest = "Tasa de inter\u00e9s", fee = "Comisi\u00f3n (% operado)",
    adv = "Advisory fee", maxpos = "Posici\u00f3n m\u00e1x.",
    threshold = "Umbral de decisi\u00f3n",
    f_threshold = "Invierte (1) si la predicci\u00f3n es mayor o igual al umbral; si no, queda en cash (0).",
    binary = "Las predicciones ya vienen como 0/1, as\u00ed que el umbral queda fijo.",
    tab_model = "Modelo", tab_bkt = "Backtest", tab_pred = "Predicciones",
    asset = "Activo",
    k_acc = "Accuracy en test", k_edge = "Ventaja contra always long",
    k_prec = "Precisi\u00f3n al decir Up", k_up = "D\u00edas que el modelo invierte",
    m_model = "Modelo", always_long = "Always long",
    h_cm = "Matriz de confusi\u00f3n", real = "Real", predicted = "Predicho", days_cm = "d\u00edas",
    h_metrics = "M\u00e9tricas: train contra test",
    f_metrics = "Si el test cae mucho respecto al train, el modelo est\u00e1 sobreajustado.",
    h_mtable = "M\u00e9tricas", measure = "Medida",
    period = "Per\u00edodo", p_test = "Test", p_train = "Train", p_all = "Train + test",
    k_eq = "Patrimonio final", k_ret = "Retorno anual", k_sharpe = "Sharpe",
    k_dd = "M\u00e1ximo drawdown",
    h_equity = "Patrimonio: modelo contra always long", test_start = "inicio del test",
    h_dd = "Ca\u00edda desde el m\u00e1ximo anterior", h_perf = "Rendimiento y trades",
    perf_rows = c("Retorno anualizado (%)", "Desv\u00edo anualizado (%)", "Sharpe anualizado"),
    y_equity = "Patrimonio (USD)", y_dd = "Ca\u00edda desde el m\u00e1ximo",
    h_scatter = "Predicci\u00f3n contra retorno real (test)",
    f_scatter = "A la derecha del umbral el modelo compra. Azul: acert\u00f3 la direcci\u00f3n siguiente.",
    h_ptime = "Predicci\u00f3n en el tiempo (test)", h_ptable = "Detalle d\u00eda a d\u00eda (test)",
    hit = "Acert\u00f3 la direcci\u00f3n", miss = "Err\u00f3 la direcci\u00f3n",
    y_real = "Retorno real hacia adelante", x_pred = "Predicci\u00f3n del modelo",
    y_pred = "Predicci\u00f3n", thr_l = "umbral",
    pt_cols = c("Fecha", "Predicci\u00f3n", "Retorno real", "Posici\u00f3n", "\u00bfAcert\u00f3?"),
    yes = "s\u00ed", no = "no",
    metric_names = c("Accuracy", "Accuracy always long", "Ventaja contra always long",
                     "Precisi\u00f3n (Up)", "Recall (Up)", "Especificidad (Down)", "F1",
                     "% d\u00edas predichos Up"),
    dt = list(info = "_START_ a _END_ de _TOTAL_", infoEmpty = "Sin datos",
              paginate = list(previous = "Anterior", `next` = "Siguiente")),
    locale = "es"
  )
)

textos_ml <- function(lang) TXT_ML[[match.arg(lang, names(TXT_ML))]]

# ------------------------------------------------------------------
# Calculations
# ------------------------------------------------------------------

COL_TRN <- "#6a4ce2"   # train
COL_TST <- "#00b894"   # test

es_binaria <- function(p) all(p %in% c(0, 1))
a_senal <- function(p, corte) if (es_binaria(p)) p else ifelse(p < corte, 0, 1)

# prices and signals of every asset for one period, on the common dates
precios_senales <- function(d, periodo, corte) {
  una <- function(s) {
    b <- d$base[[s]]
    x <- switch(periodo, train = b$x.train, test = b$x.test, all = rbind(b$x.train, b$x.test))
    p <- switch(periodo, train = d$pred.train[[s]], test = d$pred.test[[s]],
                all = c(d$pred.train[[s]], d$pred.test[[s]]))
    pr <- quantmod::Ad(x); colnames(pr) <- s
    sg <- xts::xts(a_senal(p, corte), order.by = zoo::index(x)); colnames(sg) <- s
    list(pr = pr, sg = sg)
  }
  l <- lapply(d$sym, una)
  une <- function(k) Reduce(function(u, v) merge(u, v, join = "inner"), lapply(l, `[[`, k))
  pr <- une("pr"); sg <- une("sg")
  colnames(pr) <- colnames(sg) <- d$sym
  list(pr = pr, sg = sg)
}

backtest_ml <- function(d, periodo, corte, L) {
  ps <- precios_senales(d, periodo, corte)
  p <- d$param
  st_a <- new_strategy(ps$pr, ps$sg)
  st_b <- new_strategy(ps$pr, start = "long")
  a <- silencio(backtesting(st_a, p$initEq, p$interest, p$transaction.fee, p$advisory.fee,
                            p$max.position, name = L$m_model, trace = FALSE))
  b <- silencio(backtesting(st_b, p$initEq, p$interest, p$transaction.fee, p$advisory.fee,
                            p$max.position, name = L$always_long, trace = FALSE))
  acc_a <- silencio(get_account(a, verbose = FALSE))
  acc_b <- silencio(get_account(b, verbose = FALSE))
  eq_a <- as.numeric(acc_a[, "end.eq"]); eq_b <- as.numeric(acc_b[, "end.eq"])
  list(a = a, b = b, fechas = as.Date(zoo::index(acc_a)), eq_a = eq_a, eq_b = eq_b,
       dd_a = eq_a / cummax(eq_a) - 1, dd_b = eq_b / cummax(eq_b) - 1,
       perf = silencio(get_performance(a, b, rf = p$interest, plot = FALSE)),
       tr = silencio(get_trades(a, verbose = FALSE)))
}

metricas_ml <- function(d, s, corte) {
  b <- d$base[[s]]
  list(train = silencio(ml_performance(b$IND.train, a_senal(d$pred.train[[s]], corte), verbose = FALSE)),
       test  = silencio(ml_performance(b$IND.test,  a_senal(d$pred.test[[s]],  corte), verbose = FALSE)))
}

# ------------------------------------------------------------------
# Charts
# ------------------------------------------------------------------

g_confusion <- function(cm, L) {
  cm <- as.matrix(cm)
  n <- sum(cm)
  z <- cm[2:1, , drop = FALSE]
  xl <- paste(L$real, colnames(z)); yl <- paste(L$predicted, rownames(z))
  txt <- sprintf("<b>%d</b><br>%.0f%%", as.vector(z), 100 * as.vector(z) / n)
  plotly::plot_ly(x = xl, y = yl, z = z, type = "heatmap", colors = c("#eef5fe", "#84b9f3"),
                  showscale = FALSE,
                  hovertemplate = paste0("%{y} \u00b7 %{x}: %{z} ", L$days_cm, "<extra></extra>")) |>
    plotly::add_annotations(x = rep(xl, each = 2), y = rep(yl, 2), text = txt, showarrow = FALSE,
                            font = list(size = 15, color = "#191919")) |>
    plotly::layout(xaxis = list(title = "", side = "top"), yaxis = list(title = ""),
                   margin = list(l = 10, r = 10, t = 40, b = 10),
                   font = list(family = "system-ui, -apple-system, Segoe UI, sans-serif")) |>
    plotly::config(displayModeBar = FALSE, locale = L$locale)
}

nombres_metricas <- function(m, L) if (is.null(L$metric_names)) names(m) else L$metric_names

g_metricas <- function(mm, L) {
  keep <- names(mm$train$metric) != "Always-long accuracy"
  nm <- nombres_metricas(mm$train$metric, L)[keep]
  plotly::plot_ly(y = factor(nm, levels = rev(nm))) |>
    plotly::add_bars(x = unname(mm$train$metric[keep]), name = L$train,
                     marker = list(color = COL_TRN), hovertemplate = "%{x:.3f}") |>
    plotly::add_bars(x = unname(mm$test$metric[keep]), name = L$test,
                     marker = list(color = COL_TST), hovertemplate = "%{x:.3f}") |>
    estilo(L, "", NULL, "") |>
    plotly::layout(barmode = "group", bargap = 0.35, hovermode = "y unified",
                   legend = list(traceorder = "normal"),
                   xaxis = list(tickformat = ".0%", gridcolor = "#ececec"))
}

g_equity_ml <- function(r, L, test_desde = NULL) {
  p <- plotly::plot_ly(x = r$fechas) |>
    plotly::add_lines(y = r$eq_a, name = r$a$name, line = list(color = COL_EST, width = 2),
                      hovertemplate = "%{y:$,.0f}") |>
    plotly::add_lines(y = r$eq_b, name = r$b$name, line = list(color = COL_BEN, width = 2),
                      hovertemplate = "%{y:$,.0f}") |>
    estilo(L, L$y_equity, "$,.0f")
  if (!is.null(test_desde)) {
    p <- p |> plotly::layout(
      shapes = list(list(type = "rect", xref = "x", yref = "paper", x0 = test_desde,
                         x1 = max(r$fechas), y0 = 0, y1 = 1, fillcolor = "rgba(0,184,148,0.08)",
                         line = list(width = 0), layer = "below")),
      annotations = list(list(x = test_desde, y = 1, xref = "x", yref = "paper",
                              text = paste0("  ", L$test_start), showarrow = FALSE,
                              xanchor = "left", yanchor = "top",
                              font = list(color = "#00806a", size = 11))))
  }
  p
}

g_scatter_ml <- function(df, corte, L) {
  acierto <- (df$pos == 1) == (df$y > 0)
  et <- ifelse(acierto, L$hit, L$miss)
  plotly::plot_ly(x = df$pred, y = df$y, type = "scatter", mode = "markers",
                  color = et, colors = stats::setNames(c(COL_POS, COL_NEG), c(L$hit, L$miss)),
                  marker = list(size = 8, opacity = 0.85, line = list(color = "white", width = 1)),
                  text = format(df$fecha),
                  hovertemplate = "%{text}<br>%{x:.4f} \u00b7 %{y:.2%}<extra></extra>") |>
    estilo(L, L$y_real, ".1%", L$x_pred) |>
    plotly::layout(hovermode = "closest",
                   shapes = list(list(type = "line", x0 = corte, x1 = corte, y0 = 0, y1 = 1,
                                      yref = "paper",
                                      line = list(color = "#191919", dash = "dash", width = 1)),
                                 list(type = "line", x0 = 0, x1 = 1, xref = "paper", y0 = 0, y1 = 0,
                                      line = list(color = COL_GRIS, width = 1))),
                   annotations = list(list(x = corte, y = 1, yref = "paper",
                                           text = paste0(" ", L$thr_l), showarrow = FALSE,
                                           xanchor = "left", yanchor = "top", font = list(size = 11))))
}

g_pred_tiempo <- function(df, corte, L) {
  plotly::plot_ly(x = df$fecha) |>
    plotly::add_lines(y = df$pred, name = L$y_pred, line = list(color = COL_EST, width = 1.5),
                      hovertemplate = "%{y:.4f}") |>
    plotly::add_lines(y = rep(corte, nrow(df)), name = L$thr_l,
                      line = list(color = "#191919", dash = "dash", width = 1),
                      hovertemplate = "%{y:.4f}") |>
    estilo(L, L$y_pred)
}

# ------------------------------------------------------------------
# UI
# ------------------------------------------------------------------

ui_ml <- function(d, L) {
  sel_activo <- if (length(d$sym) > 1)
    shiny::selectInput("activo", L$asset, choices = d$sym, width = "220px") else NULL
  bslib::page_navbar(
    title = shiny::tags$span(shiny::tags$b("BDIort"), " \u00b7 ", L$app_title),
    lang = L$locale,
    theme = bslib::bs_theme(version = 5, primary = COL_EST,
                            base_font = bslib::font_collection("system-ui", "-apple-system",
                                                               "Segoe UI", "sans-serif")),
    fillable = FALSE,
    header = shiny::tags$style(shiny::HTML(
      ".tabla-compacta { overflow-x: auto; }
       .tabla-compacta td, .tabla-compacta th { white-space: nowrap; font-size: .85rem; }")),
    sidebar = bslib::sidebar(
      width = 300,
      shiny::tags$h6(L$data),
      shiny::uiOutput("info_datos"),
      shiny::tags$hr(),
      shiny::tags$h6(L$threshold),
      shiny::uiOutput("ui_corte"),
      shiny::tags$hr(),
      shiny::tags$h6(L$params),
      shiny::tableOutput("param")
    ),
    bslib::nav_panel(L$tab_model,
      sel_activo,
      bslib::layout_columns(col_widths = c(3, 3, 3, 3),
        tarjeta(L$k_acc, "kpi_acc"), tarjeta(L$k_edge, "kpi_edge"),
        tarjeta(L$k_prec, "kpi_prec"), tarjeta(L$k_up, "kpi_up")),
      bslib::layout_columns(col_widths = c(6, 6),
        bslib::card(bslib::card_header(paste(L$h_cm, "\u00b7", L$train)),
                    plotly::plotlyOutput("p_cm_train", height = "290px")),
        bslib::card(bslib::card_header(paste(L$h_cm, "\u00b7", L$test)),
                    plotly::plotlyOutput("p_cm_test", height = "290px"))),
      bslib::layout_columns(col_widths = c(7, 5),
        bslib::card(bslib::card_header(L$h_metrics), plotly::plotlyOutput("p_met", height = "340px"),
                    bslib::card_footer(class = "small text-muted", L$f_metrics)),
        bslib::card(bslib::card_header(L$h_mtable),
                    shiny::tags$div(class = "tabla-compacta", shiny::tableOutput("t_met"))))
    ),
    bslib::nav_panel(L$tab_bkt,
      shiny::radioButtons("periodo", L$period, inline = TRUE,
                          stats::setNames(c("test", "train", "all"), c(L$p_test, L$p_train, L$p_all))),
      bslib::layout_columns(col_widths = c(3, 3, 3, 3),
        tarjeta(L$k_eq, "kpi_eq"), tarjeta(L$k_ret, "kpi_ret"),
        tarjeta(L$k_sharpe, "kpi_sharpe"), tarjeta(L$k_dd, "kpi_dd")),
      bslib::card(bslib::card_header(L$h_equity), plotly::plotlyOutput("p_equity", height = "380px")),
      bslib::layout_columns(col_widths = c(7, 5),
        bslib::card(bslib::card_header(L$h_dd), plotly::plotlyOutput("p_dd", height = "300px")),
        bslib::card(bslib::card_header(L$h_perf),
                    shiny::tags$div(class = "tabla-compacta", shiny::tableOutput("t_perf"),
                                    shiny::tableOutput("t_trades_stat"))))
    ),
    bslib::nav_panel(L$tab_pred,
      if (length(d$sym) > 1) shiny::selectInput("activo_p", L$asset, choices = d$sym, width = "220px"),
      bslib::layout_columns(col_widths = c(6, 6),
        bslib::card(bslib::card_header(L$h_scatter), plotly::plotlyOutput("p_scatter", height = "380px"),
                    bslib::card_footer(class = "small text-muted", L$f_scatter)),
        bslib::card(bslib::card_header(L$h_ptime), plotly::plotlyOutput("p_pred_t", height = "380px"))),
      bslib::card(bslib::card_header(L$h_ptable), DT::DTOutput("t_pred"))
    ),
    bslib::nav_spacer(),
    bslib::nav_item(shiny::tags$span(class = "small text-muted", L$course))
  )
}

# ------------------------------------------------------------------
# Server
# ------------------------------------------------------------------

signo_pct <- function(x) paste0(ifelse(x >= 0, "+", ""), fmt_pct(x))

server_ml <- function(d, L) {
  function(input, output, session) {
    todas <- unlist(c(d$pred.train, d$pred.test))
    binaria <- es_binaria(todas)

    output$info_datos <- shiny::renderUI({
      b <- d$base[[1]]
      fila <- function(et, val) shiny::tags$tr(shiny::tags$td(class = "text-muted pe-3", et),
                                               shiny::tags$td(val))
      rango <- function(z) paste0(format(stats::start(z)), " / ", format(stats::end(z)),
                                  " (", nrow(z), " ", L$days, ")")
      shiny::tagList(
        shiny::tags$table(class = "small", style = "width:100%",
          if (nzchar(d$model)) fila(L$model, shiny::tags$b(d$model)),
          fila(L$assets, paste(d$sym, collapse = ", ")),
          fila(L$train, rango(b$IND.train)),
          fila(L$test, rango(b$IND.test))))
    })

    output$ui_corte <- shiny::renderUI({
      if (binaria) return(shiny::tags$p(class = "small text-muted", L$binary))
      q <- stats::quantile(todas, c(0.02, 0.98), names = FALSE)
      lo <- min(q[1], d$threshold); hi <- max(q[2], d$threshold)
      shiny::tagList(
        shiny::sliderInput("corte", NULL, min = signif(lo, 3), max = signif(hi, 3),
                           value = d$threshold, step = signif((hi - lo) / 200, 2), ticks = FALSE),
        shiny::tags$p(class = "small text-muted", L$f_threshold))
    })
    corte <- shiny::reactive(if (binaria || is.null(input$corte)) d$threshold else input$corte)

    output$param <- shiny::renderTable({
      p <- d$param
      et <- c(L$init_eq, L$interest, L$fee, L$adv)
      v <- c(fmt_usd(p$initEq), fmt_pct(p$interest, 2), fmt_pct(p$transaction.fee, 2),
             fmt_pct(p$advisory.fee, 2))
      et <- c(et, paste(L$maxpos, d$sym)); v <- c(v, fmt_pct(p$max.position, 0))
      df <- data.frame(et, v); names(df) <- c(L$param, L$value); df
    }, spacing = "xs", width = "100%")

    # ---- Model
    activo <- shiny::reactive(if (is.null(input$activo)) d$sym[1] else input$activo)
    mm <- shiny::reactive(metricas_ml(d, activo(), corte()))
    met <- function(m, k) unname(m$metric[k])
    output$kpi_acc <- shiny::renderUI(kpi_html(
      fmt_pct(met(mm()$test, "Accuracy")), fmt_pct(met(mm()$test, "Always-long accuracy")),
      L$m_model, L$always_long))
    output$kpi_edge <- shiny::renderUI(kpi_html(
      signo_pct(met(mm()$test, "Edge vs always-long")), signo_pct(met(mm()$train, "Edge vs always-long")),
      L$test, L$train, COL_TRN))
    output$kpi_prec <- shiny::renderUI(kpi_html(
      fmt_pct(met(mm()$test, "Precision (Up)")), fmt_pct(met(mm()$train, "Precision (Up)")),
      L$test, L$train, COL_TRN))
    output$kpi_up <- shiny::renderUI(kpi_html(
      fmt_pct(met(mm()$test, "% days predicted Up")), fmt_pct(met(mm()$train, "% days predicted Up")),
      L$test, L$train, COL_TRN))
    output$p_cm_train <- plotly::renderPlotly(g_confusion(mm()$train$confusion, L))
    output$p_cm_test <- plotly::renderPlotly(g_confusion(mm()$test$confusion, L))
    output$p_met <- plotly::renderPlotly(g_metricas(mm(), L))
    output$t_met <- shiny::renderTable({
      df <- data.frame(nombres_metricas(mm()$train$metric, L),
                       sprintf("%.3f", mm()$train$metric), sprintf("%.3f", mm()$test$metric))
      names(df) <- c(L$measure, L$train, L$test); df
    }, width = "100%")

    # ---- Backtest
    bt <- shiny::reactive(backtest_ml(d, input$periodo, corte(), L))
    output$kpi_eq <- shiny::renderUI({ r <- bt()
      kpi_html(fmt_usd(utils::tail(r$eq_a, 1)), fmt_usd(utils::tail(r$eq_b, 1)), r$a$name, r$b$name) })
    output$kpi_ret <- shiny::renderUI({ p <- bt()$perf
      kpi_html(paste0(sprintf("%.2f", p[1, 1]), "%"), paste0(sprintf("%.2f", p[1, 2]), "%"),
               L$m_model, L$always_long) })
    output$kpi_sharpe <- shiny::renderUI({ p <- bt()$perf
      kpi_html(sprintf("%.2f", p[3, 1]), sprintf("%.2f", p[3, 2]), L$m_model, L$always_long) })
    output$kpi_dd <- shiny::renderUI({ r <- bt()
      kpi_html(fmt_pct(min(r$dd_a)), fmt_pct(min(r$dd_b)), r$a$name, r$b$name) })
    output$p_equity <- plotly::renderPlotly({
      desde <- if (input$periodo == "all") as.Date(stats::start(d$base[[1]]$x.test)) else NULL
      g_equity_ml(bt(), L, desde)
    })
    output$p_dd <- plotly::renderPlotly({
      r <- bt()
      plotly::plot_ly(x = r$fechas) |>
        plotly::add_lines(y = r$dd_a, name = r$a$name, fill = "tozeroy",
                          fillcolor = "rgba(37,125,224,0.15)",
                          line = list(color = COL_EST, width = 2), hovertemplate = "%{y:.2%}") |>
        plotly::add_lines(y = r$dd_b, name = r$b$name, line = list(color = COL_BEN, width = 2),
                          hovertemplate = "%{y:.2%}") |>
        estilo(L, L$y_dd, ".0%")
    })
    output$t_perf <- shiny::renderTable({
      p <- bt()$perf
      filas <- if (is.null(L$perf_rows)) rownames(p) else L$perf_rows
      df <- data.frame(filas, round(p[, 1], 2), round(p[, 2], 2))
      names(df) <- c(L$measure, L$m_model, L$always_long); df
    }, width = "100%")
    output$t_trades_stat <- shiny::renderTable({
      s <- bt()$tr$stat
      filas <- intersect(c("num_trades", "prof_trades", "Fee", "avg_win_trades", "avg_loss_trades",
                           "mean_mae", "mean_mfe", "mean_duration"), rownames(s))
      df <- data.frame(filas, round(s[filas, 1], 2)); names(df) <- c(L$measure, L$m_model); df
    }, width = "100%")

    # ---- Predictions
    activo_p <- shiny::reactive(if (is.null(input$activo_p)) d$sym[1] else input$activo_p)
    test_df <- shiny::reactive({
      s <- activo_p(); b <- d$base[[s]]; p <- d$pred.test[[s]]
      y <- if ("r.fwd" %in% colnames(b$x.test)) b$x.test$r.fwd else b$IND.test$y
      data.frame(fecha = as.Date(zoo::index(b$IND.test)), pred = p, y = as.numeric(y),
                 pos = a_senal(p, corte()))
    })
    output$p_scatter <- plotly::renderPlotly(g_scatter_ml(test_df(), corte(), L))
    output$p_pred_t <- plotly::renderPlotly(g_pred_tiempo(test_df(), corte(), L))
    output$t_pred <- DT::renderDT({
      df <- test_df()
      df$ok <- ifelse((df$pos == 1) == (df$y > 0), L$yes, L$no)
      names(df) <- L$pt_cols
      DT::datatable(df[nrow(df):1, ], rownames = FALSE,
                    options = list(pageLength = 10, dom = "tip", language = L$dt)) |>
        DT::formatRound(L$pt_cols[2], 5) |>
        DT::formatPercentage(L$pt_cols[3], 2) |>
        DT::formatStyle(L$pt_cols[1], whiteSpace = "nowrap") |>
        DT::formatStyle(L$pt_cols[5], color = DT::styleEqual(c(L$yes, L$no), c(COL_POS, COL_NEG)),
                        fontWeight = "600")
    })
  }
}

app_ml <- function(d, lang = "en") {
  L <- textos_ml(lang)
  shiny::shinyApp(ui_ml(d, L), server_ml(d, L))
}
