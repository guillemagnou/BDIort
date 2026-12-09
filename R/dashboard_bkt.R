################################################################################
# DASHBOARD OF BACKTEST RESULTS
#
# Read-only Shiny dashboard for a strategy and its benchmark (two 'bkt'
# objects). Needs the suggested packages shiny, bslib, DT and plotly.
################################################################################

#' Dashboard of backtest results
#'
#' Opens an interactive dashboard (a Shiny app in the browser) to explore the
#' results of a strategy against its benchmark: equity, relative performance,
#' drawdowns, trades (with MAE, MFE and duration), positions and the account.
#' Everything shown is computed with \code{get_account}, \code{get_portfolio},
#' \code{get_trades}, \code{get_drawdown} and \code{get_performance}.
#'
#' @param strategy object of class \code{bkt} with the strategy, or the path
#'   to an \code{.rds} file created with \code{save_dashboard_bkt}.
#' @param benchmark object of class \code{bkt} with the benchmark. Not used
#'   when \code{strategy} is a file path.
#' @param description optional text shown in the side panel.
#' @param lang language of the dashboard: \code{"en"} (default) or \code{"es"}.
#' @param ... further arguments passed to \code{shiny::runApp}, for example
#'   \code{port} or \code{launch.browser}.
#' @param file path of the \code{.rds} file to create.
#'
#' @details The dashboard needs the packages 'shiny', 'bslib', 'DT' and
#'   'plotly'. \code{dashboard_bkt} blocks the R session until the app is
#'   closed. \code{save_dashboard_bkt} stores both objects in an \code{.rds}
#'   file that can be opened later with \code{dashboard_bkt(file)}.
#'
#' @return \code{dashboard_bkt} is called for its side effect and returns
#'   invisibly. \code{save_dashboard_bkt} returns the file path invisibly.
#'
#' @seealso \code{\link{backtesting}}, \code{\link{get_trades}},
#'   \code{\link{get_performance}}
#'
#' @examples
#' data(SPY)
#' s <- strategy(signal(indicators(SPY, "RSI"), m = c(30, 70)), longonly = TRUE)
#' b <- strategy(new_signal(quantmod::Ad(SPY)))
#' a4 <- backtesting(s, 10000, 0.025, 0.001, 0.01, 1, name = "RSI", trace = FALSE)
#' b4 <- backtesting(b, 10000, 0.025, 0.001, 0.01, 1, name = "Buy & hold", trace = FALSE)
#' f <- save_dashboard_bkt(a4, b4, file.path(tempdir(), "rsi.rds"))
#' if (interactive()) {
#'   dashboard_bkt(a4, b4)
#'   dashboard_bkt(f, lang = "es")
#' }
#' @export
dashboard_bkt <- function(strategy, benchmark = NULL, description = "", lang = "en", ...) {
  lang <- match.arg(lang, c("en", "es"))
  check_dashboard_pkgs("dashboard_bkt", lang)
  if (is.character(strategy)) {
    d <- read_dashboard_bkt(strategy)
  } else {
    if (!inherits(strategy, "bkt")) stop("object strategy must be class 'bkt' ", call. = FALSE)
    if (!inherits(benchmark, "bkt")) stop("object benchmark must be class 'bkt' ", call. = FALSE)
    d <- list(strategy = strategy, benchmark = benchmark, description = description)
  }
  shiny::runApp(app_bkt(d, lang = lang), ...)
  invisible(NULL)
}

# Stops with a clear message (in the dashboard language) when a suggested
# package needed by the dashboards is not installed.
check_dashboard_pkgs <- function(fun, lang = "en") {
  pk <- c("shiny", "bslib", "DT", "plotly")
  falta <- pk[!vapply(pk, requireNamespace, logical(1), quietly = TRUE)]
  if (!length(falta)) return(invisible(TRUE))
  inst <- paste0("install.packages(c(", paste0('"', falta, '"', collapse = ", "), "))")
  msg <- if (identical(lang, "es")) {
    paste0(fun, "() necesita estos paquetes que no est\u00e1n instalados: ",
           paste(falta, collapse = ", "), ".\nInstalalos con:\n  ", inst)
  } else {
    paste0(fun, "() needs these packages, which are not installed: ",
           paste(falta, collapse = ", "), ".\nInstall them with:\n  ", inst)
  }
  stop(msg, call. = FALSE)
}

#' @rdname dashboard_bkt
#' @export
save_dashboard_bkt <- function(strategy, benchmark, file = "bkt.rds", description = "") {
  if (!inherits(strategy, "bkt")) stop("object strategy must be class 'bkt' ", call. = FALSE)
  if (!inherits(benchmark, "bkt")) stop("object benchmark must be class 'bkt' ", call. = FALSE)
  saveRDS(list(strategy = strategy, benchmark = benchmark, description = description), file)
  invisible(file)
}

# Colors (validated categorical palette: 1 = blue, 2 = orange)
COL_EST  <- "#257de0"   # strategy
COL_BEN  <- "#f47230"   # benchmark
COL_POS  <- "#1b64be"   # winning trade
COL_NEG  <- "#dc3c3d"   # losing trade
COL_GRIS <- "#9c9c9c"
COL_ACT  <- c("#257de0", "#f47230", "#00b894", "#f2a600",
              "#ee7fac", "#008a17", "#6a4ce2", "#ec4647")

# ------------------------------------------------------------------
# Texts (English by default, lang = "es" for Spanish).
# The same structure can be reused by the ML dashboard.
# ------------------------------------------------------------------

TXT_BKT <- list(
  en = list(
    app_title = "Backtest results", course = "Big Data in Investments \u00b7 ORT",
    data = "Data", strategy = "Strategy", benchmark = "Benchmark", assets = "Assets",
    from = "From", to = "To", days = "Days", params = "Backtest parameters",
    param = "Parameter", value = "Value", init_eq = "Initial capital",
    interest = "Interest rate", fee = "Commission (% traded)", adv = "Advisory fee",
    tab_summary = "Summary", tab_dd = "Drawdowns", tab_trades = "Trades",
    tab_pos = "Positions and account",
    k_eq = "Final equity", k_ret = "Annual return", k_sharpe = "Sharpe", k_dd = "Max drawdown",
    h_equity = "Equity: strategy vs benchmark", h_perf = "Annualized performance",
    h_trades_sum = "Trades summary", h_rel = "Relative performance",
    f_rel = "Strategy equity divided by benchmark equity. Above 1, the strategy is ahead.",
    measure = "Measure",
    perf_rows = NULL,
    h_dd = "Drop from previous peak", top_dd = "Top 5 drawdowns",
    dd_cols = c("From", "Trough", "To", "Drop %", "Days", "To trough", "Recovery"),
    no_dd = "No drawdowns",
    asset = "Asset", all = "All", result = "Result", winners = "Winners", losers = "Losers",
    winner = "Winner", loser = "Loser",
    h_maemfe = "MAE vs MFE of each trade",
    f_maemfe = "MAE: worst drop while the trade was open. MFE: best gain it reached.",
    h_dur = "Duration vs return", h_price = "Price with entries and exits",
    h_tr_table = "Trades table", h_tr_stats = "Trades statistics",
    tr_cols = c("Asset", "Type", "Qty", "Entry", "Exit", "Entry price", "Exit price",
                "Gross", "Commission", "Net", "Return", "MAE", "MFE", "Days"),
    h_pos = "Portfolio composition", h_contrib = "Where did the result come from?",
    h_account = "Account summary", h_daily = "Daily account",
    acc_rows = c("Initial capital", "Commissions", "Interest", "Advisory fee", "Result",
                 "Final equity"),
    concept = "Item", pct_init = "% of initial capital", date = "Date",
    y_equity = "Equity (USD)", y_dd = "Drop from peak", y_rel = "Strategy / benchmark",
    y_mfe = "MFE (best moment)", x_mae = "MAE (worst moment)",
    y_trade_ret = "Net trade return", x_dur = "Duration (days)",
    y_price = "Adjusted price", entry = "Entry", exit = "Exit",
    y_weight = "Weight in equity", x_contrib = "Contribution to result (USD)",
    net_result = "Net result", duration = "Duration", days_l = "days",
    demo_desc = "Package demo: RSI(30,70) on SPY + SMA(10) on QQQ, long only, 50% / 50%",
    dt = NULL, locale = "en"
  ),
  es = list(
    app_title = "Resultados del backtest", course = "Big Data en Inversiones \u00b7 ORT",
    data = "Datos", strategy = "Estrategia", benchmark = "Benchmark", assets = "Activos",
    from = "Desde", to = "Hasta", days = "D\u00edas", params = "Par\u00e1metros del backtest",
    param = "Par\u00e1metro", value = "Valor", init_eq = "Capital inicial",
    interest = "Tasa de inter\u00e9s", fee = "Comisi\u00f3n (% operado)", adv = "Advisory fee",
    tab_summary = "Resumen", tab_dd = "Drawdowns", tab_trades = "Trades",
    tab_pos = "Posiciones y cuenta",
    k_eq = "Patrimonio final", k_ret = "Retorno anual", k_sharpe = "Sharpe",
    k_dd = "M\u00e1ximo drawdown",
    h_equity = "Patrimonio: estrategia contra benchmark", h_perf = "Rendimiento anualizado",
    h_trades_sum = "Resumen de los trades", h_rel = "Rendimiento relativo",
    f_rel = "Patrimonio de la estrategia dividido el del benchmark. Por encima de 1, la estrategia va ganando.",
    measure = "Medida",
    perf_rows = c("Retorno anualizado (%)", "Desv\u00edo anualizado (%)", "Sharpe anualizado"),
    h_dd = "Ca\u00edda desde el m\u00e1ximo anterior", top_dd = "Top 5 drawdowns",
    dd_cols = c("Desde", "M\u00ednimo", "Hasta", "Ca\u00edda %", "D\u00edas", "Al m\u00ednimo", "Recup."),
    no_dd = "Sin drawdowns",
    asset = "Activo", all = "Todos", result = "Resultado", winners = "Ganadores",
    losers = "Perdedores", winner = "Ganador", loser = "Perdedor",
    h_maemfe = "MAE contra MFE de cada trade",
    f_maemfe = "MAE: peor ca\u00edda mientras el trade estaba abierto. MFE: mejor ganancia que lleg\u00f3 a tener.",
    h_dur = "Duraci\u00f3n contra rendimiento", h_price = "Precio con entradas y salidas",
    h_tr_table = "Tabla de trades", h_tr_stats = "Estad\u00edsticas de los trades",
    tr_cols = c("Activo", "Tipo", "Cant.", "Entrada", "Salida", "P. entrada", "P. salida",
                "Bruto", "Comisi\u00f3n", "Neto", "Rend.", "MAE", "MFE", "D\u00edas"),
    h_pos = "Composici\u00f3n del portafolio", h_contrib = "\u00bfDe d\u00f3nde sali\u00f3 el resultado?",
    h_account = "Resumen de la cuenta", h_daily = "Cuenta d\u00eda a d\u00eda",
    acc_rows = c("Capital inicial", "Comisiones", "Intereses", "Advisory fee", "Resultado",
                 "Patrimonio final"),
    concept = "Concepto", pct_init = "% del capital inicial", date = "Fecha",
    y_equity = "Patrimonio (USD)", y_dd = "Ca\u00edda desde el m\u00e1ximo", y_rel = "Estrategia / benchmark",
    y_mfe = "MFE (mejor momento)", x_mae = "MAE (peor momento)",
    y_trade_ret = "Rendimiento neto del trade", x_dur = "Duraci\u00f3n (d\u00edas)",
    y_price = "Precio ajustado", entry = "Entrada", exit = "Salida",
    y_weight = "Peso en el patrimonio", x_contrib = "Aporte al resultado (USD)",
    net_result = "Resultado neto", duration = "Duraci\u00f3n", days_l = "d\u00edas",
    demo_desc = "Demo del paquete: RSI(30,70) en SPY + SMA(10) en QQQ, long only, 50% / 50%",
    dt = list(info = "_START_ a _END_ de _TOTAL_", infoEmpty = "Sin datos",
              paginate = list(previous = "Anterior", `next` = "Siguiente")),
    locale = "es"
  )
)

textos <- function(lang) {
  lang <- match.arg(lang, names(TXT_BKT))
  TXT_BKT[[lang]]
}

# ------------------------------------------------------------------
# Data
# ------------------------------------------------------------------

read_dashboard_bkt <- function(path) {
  x <- readRDS(path)
  if (!is.list(x) || !inherits(x$strategy, "bkt") || !inherits(x$benchmark, "bkt"))
    stop("the file must be a list with 'strategy' and 'benchmark' (bkt objects); ",
         "use save_dashboard_bkt()", call. = FALSE)
  if (is.null(x$description)) x$description <- ""
  x
}

# ------------------------------------------------------------------
# Calculations (everything comes from the package functions)
# ------------------------------------------------------------------

silencio <- function(expr) {
  # package functions print and sometimes plot: keep them quiet
  grDevices::pdf(NULL); on.exit(grDevices::dev.off())
  out <- NULL
  utils::capture.output(out <- expr)
  out
}

analizar_bkt <- function(d) {
  a <- d$strategy; b <- d$benchmark
  rf <- as.numeric(a$param$interest)
  # get_account() always returns xts (a$account is a data.frame when trace = FALSE)
  acc_a <- silencio(get_account(a, verbose = FALSE))
  acc_b <- silencio(get_account(b, verbose = FALSE))
  eq_a <- acc_a[, "end.eq"]; eq_b <- acc_b[, "end.eq"]
  dd <- function(eq) as.numeric(eq / cummax(eq) - 1)
  list(
    a = a, b = b, rf = rf, description = d$description,
    fechas = as.Date(index(eq_a)),
    eq_a = as.numeric(eq_a), eq_b = as.numeric(eq_b),
    dd_a = dd(eq_a), dd_b = dd(eq_b),
    perf = silencio(get_performance(a, b, rf = rf, plot = FALSE)),
    tr_a = silencio(get_trades(a, verbose = FALSE)),
    dd_tab_a = silencio(get_drawdown(a, digits = 3, top = 5, verbose = FALSE)),
    dd_tab_b = silencio(get_drawdown(b, digits = 3, top = 5, verbose = FALSE)),
    port = silencio(get_portfolio(a, verbose = FALSE)),
    acc  = acc_a
  )
}

# ------------------------------------------------------------------
# Charts (plotly, one scale per chart)
# ------------------------------------------------------------------

estilo <- function(p, L, ytitle = "", yfmt = NULL, xtitle = "") {
  p |> plotly::layout(
    hovermode = "x unified",
    xaxis = list(title = xtitle, showgrid = FALSE, zeroline = FALSE),
    yaxis = list(title = ytitle, gridcolor = "#ececec", zeroline = FALSE, tickformat = yfmt),
    legend = list(orientation = "h", x = 0, y = 1.08),
    margin = list(l = 10, r = 10, t = 30, b = 10),
    font = list(family = "system-ui, -apple-system, Segoe UI, sans-serif", size = 12),
    paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)"
  ) |> plotly::config(displaylogo = FALSE, locale = L$locale,
              modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d"))
}

g_equity <- function(r, L) {
  plotly::plot_ly(x = r$fechas) |>
    plotly::add_lines(y = r$eq_a, name = r$a$name, line = list(color = COL_EST, width = 2),
              hovertemplate = "%{y:$,.0f}") |>
    plotly::add_lines(y = r$eq_b, name = r$b$name, line = list(color = COL_BEN, width = 2),
              hovertemplate = "%{y:$,.0f}") |>
    estilo(L, L$y_equity, "$,.0f")
}

g_drawdown <- function(r, L) {
  plotly::plot_ly(x = r$fechas) |>
    plotly::add_lines(y = r$dd_a, name = r$a$name, fill = "tozeroy",
              fillcolor = "rgba(37,125,224,0.15)", line = list(color = COL_EST, width = 2),
              hovertemplate = "%{y:.2%}") |>
    plotly::add_lines(y = r$dd_b, name = r$b$name, line = list(color = COL_BEN, width = 2),
              hovertemplate = "%{y:.2%}") |>
    estilo(L, L$y_dd, ".0%")
}

g_relativo <- function(r, L) {
  rel <- r$eq_a / r$eq_b
  plotly::plot_ly(x = r$fechas) |>
    plotly::add_lines(y = rep(1, length(rel)), name = "1", line = list(color = COL_GRIS, dash = "dash", width = 1),
              hoverinfo = "skip") |>
    plotly::add_lines(y = rel, name = paste(r$a$name, "/", r$b$name),
              line = list(color = COL_EST, width = 2), hovertemplate = "%{y:.3f}") |>
    estilo(L, L$y_rel, ".2f") |>
    plotly::layout(showlegend = FALSE)
}

etiqueta_res <- function(tr, L) ifelse(tr$net.result >= 0, L$winner, L$loser)
colores_res <- function(L) stats::setNames(c(COL_POS, COL_NEG), c(L$winner, L$loser))

g_mae_mfe <- function(tr, L) {
  plotly::plot_ly(tr, x = ~mae, y = ~mfe, type = "scatter", mode = "markers",
          color = etiqueta_res(tr, L), colors = colores_res(L),
          marker = list(size = 10, line = list(color = "white", width = 1.5)),
          text = ~paste0(symbol, "  ", open.day, " \u2192 ", close.day,
                         "<br>", L$net_result, ": ", sprintf("%.2f", net.result),
                         "<br>", L$duration, ": ", duration, " ", L$days_l),
          hovertemplate = "%{text}<br>MAE %{x:.2%} \u00b7 MFE %{y:.2%}<extra></extra>") |>
    estilo(L, L$y_mfe, ".1%", L$x_mae) |>
    plotly::layout(hovermode = "closest", xaxis = list(tickformat = ".1%"))
}

g_duracion <- function(tr, L) {
  plotly::plot_ly(tr, x = ~duration, y = ~perform, type = "scatter", mode = "markers",
          color = etiqueta_res(tr, L), colors = colores_res(L),
          marker = list(size = 10, line = list(color = "white", width = 1.5)),
          text = ~paste0(symbol, "  ", open.day, " \u2192 ", close.day),
          hovertemplate = paste0("%{text}<br>%{x} ", L$days_l, " \u00b7 %{y:.2%}<extra></extra>")) |>
    estilo(L, L$y_trade_ret, ".1%", L$x_dur) |>
    plotly::layout(hovermode = "closest")
}

g_precio_trades <- function(r, sym, L) {
  pr <- r$a$price[, sym]
  tr <- r$tr_a$trades; tr <- tr[tr$symbol == sym, , drop = FALSE]
  p <- plotly::plot_ly(x = as.Date(index(pr))) |>
    plotly::add_lines(y = as.numeric(pr), name = sym, line = list(color = COL_GRIS, width = 1.5),
              hovertemplate = "%{y:.2f}")
  if (nrow(tr)) {
    p <- p |>
      plotly::add_markers(x = as.Date(tr$open.day), y = tr$open.price, name = L$entry,
                  marker = list(symbol = "triangle-up", size = 11, color = COL_EST,
                                line = list(color = "white", width = 1)),
                  hovertemplate = paste(L$entry, "%{y:.2f}")) |>
      plotly::add_markers(x = as.Date(tr$close.day), y = tr$close.price, name = L$exit,
                  marker = list(symbol = "triangle-down", size = 11, color = COL_BEN,
                                line = list(color = "white", width = 1)),
                  hovertemplate = paste(L$exit, "%{y:.2f}"))
  }
  estilo(p, L, L$y_price)
}

g_posiciones <- function(r, L) {
  po <- r$port; cols <- setdiff(colnames(po), "end.eq")
  w <- as.matrix(po[, cols]) / as.numeric(po[, "end.eq"])
  p <- plotly::plot_ly(x = as.Date(index(po)))
  for (i in seq_along(cols)) {
    colr <- if (cols[i] == "cash") "#c4c4c4" else COL_ACT[i]
    p <- p |> plotly::add_trace(y = w[, i], name = cols[i], type = "scatter", mode = "none",
                        stackgroup = "one", fillcolor = colr, hovertemplate = "%{y:.1%}")
  }
  estilo(p, L, L$y_weight, ".0%")
}

cuenta_resumen <- function(ac, L) {
  ret <- grep("^ret\\.", colnames(ac), value = TRUE)
  v <- c(as.numeric(ac[1, "ini.eq"]), sum(ac[, "fees"]), sum(ac[, "interest"]),
         sum(ac[, "advisory.fee"]), colSums(ac[, ret, drop = FALSE]),
         as.numeric(tail(ac[, "end.eq"], 1)))
  names(v) <- c(L$acc_rows[1:4], paste(L$acc_rows[5], sub("^ret\\.", "", ret)), L$acc_rows[6])
  v
}

g_aportes <- function(r, L) {
  v <- cuenta_resumen(r$acc, L)
  v <- v[-c(1, length(v))]                    # without initial and final equity
  ret <- grep(paste0("^", L$acc_rows[5], " "), names(v))
  names(v)[ret] <- sub(paste0("^", L$acc_rows[5], " "), "", names(v)[ret])
  v <- c(v[ret], v[-ret])                     # assets first, then interest and costs
  plotly::plot_ly(x = unname(v), y = factor(names(v), levels = rev(names(v))), type = "bar",
          orientation = "h", marker = list(color = ifelse(v >= 0, COL_POS, COL_NEG)),
          text = sprintf("%+.0f", v), textposition = "outside",
          hovertemplate = "%{y}: %{x:$,.2f}<extra></extra>") |>
    estilo(L, "", NULL, L$x_contrib) |>
    plotly::layout(hovermode = "closest",
           xaxis = list(tickformat = "$,.0f",
                        range = c(min(0, min(v)), max(0, max(v))) + c(-0.2, 0.2) * diff(range(c(0, v)))))
}

# ------------------------------------------------------------------
# UI
# ------------------------------------------------------------------

tarjeta <- function(titulo, id) {
  bslib::value_box(title = titulo, value = shiny::uiOutput(id), theme = "light",
            showcase = NULL, max_height = "130px")
}

ui_bkt <- function(L) {
  bslib::page_navbar(
    title = shiny::tags$span(shiny::tags$b("BDIort"), " \u00b7 ", L$app_title),
    lang = L$locale,
    theme = bslib::bs_theme(version = 5, primary = COL_EST,
                     base_font = bslib::font_collection("system-ui", "-apple-system", "Segoe UI", "sans-serif")),
    fillable = FALSE,
    header = shiny::tags$style(shiny::HTML(
      ".tabla-compacta { overflow-x: auto; }
       .tabla-compacta td, .tabla-compacta th { white-space: nowrap; font-size: .85rem; }")),
    sidebar = bslib::sidebar(
      width = 290,
      shiny::tags$h6(L$data),
      shiny::uiOutput("info_datos"),
      shiny::tags$hr(),
      shiny::tags$h6(L$params),
      shiny::tableOutput("param")
    ),
    bslib::nav_panel(L$tab_summary,
      bslib::layout_columns(col_widths = c(3, 3, 3, 3),
        tarjeta(L$k_eq, "kpi_eq"), tarjeta(L$k_ret, "kpi_ret"),
        tarjeta(L$k_sharpe, "kpi_sharpe"), tarjeta(L$k_dd, "kpi_dd")),
      bslib::card(bslib::card_header(L$h_equity), plotly::plotlyOutput("p_equity", height = "380px")),
      bslib::layout_columns(col_widths = c(6, 6),
        bslib::card(bslib::card_header(L$h_perf), shiny::tableOutput("t_perf")),
        bslib::card(bslib::card_header(L$h_trades_sum), shiny::tableOutput("t_stat_corta"))),
      bslib::card(bslib::card_header(shiny::textOutput("rel_tit", inline = TRUE)),
           plotly::plotlyOutput("p_rel", height = "300px"),
           bslib::card_footer(class = "small text-muted", L$f_rel))
    ),
    bslib::nav_panel(L$tab_dd,
      bslib::card(bslib::card_header(L$h_dd), plotly::plotlyOutput("p_dd", height = "360px")),
      bslib::card(bslib::card_header(shiny::textOutput("dd_tit_a", inline = TRUE)),
           shiny::tags$div(class = "tabla-compacta", shiny::tableOutput("t_dd_a"))),
      bslib::card(bslib::card_header(shiny::textOutput("dd_tit_b", inline = TRUE)),
           shiny::tags$div(class = "tabla-compacta", shiny::tableOutput("t_dd_b")))
    ),
    bslib::nav_panel(L$tab_trades,
      bslib::layout_columns(col_widths = c(4, 4, 4),
        shiny::selectInput("tr_sym", L$asset, choices = stats::setNames("all", L$all)),
        shiny::radioButtons("tr_res", L$result, inline = TRUE,
                     stats::setNames(c("all", "pos", "neg"), c(L$all, L$winners, L$losers))),
        shiny::tags$div()),
      bslib::layout_columns(col_widths = c(6, 6),
        bslib::card(bslib::card_header(L$h_maemfe), plotly::plotlyOutput("p_maemfe", height = "330px"),
             bslib::card_footer(class = "small text-muted", L$f_maemfe)),
        bslib::card(bslib::card_header(L$h_dur), plotly::plotlyOutput("p_dur", height = "330px"))),
      bslib::card(bslib::card_header(L$h_price), plotly::plotlyOutput("p_precio", height = "320px")),
      bslib::card(bslib::card_header(L$h_tr_table), DT::DTOutput("t_trades")),
      bslib::card(bslib::card_header(L$h_tr_stats), shiny::tableOutput("t_stat"))
    ),
    bslib::nav_panel(L$tab_pos,
      bslib::card(bslib::card_header(L$h_pos), plotly::plotlyOutput("p_pos", height = "330px")),
      bslib::layout_columns(col_widths = c(6, 6),
        bslib::card(bslib::card_header(L$h_contrib), plotly::plotlyOutput("p_aportes", height = "320px")),
        bslib::card(bslib::card_header(L$h_account), shiny::tableOutput("t_cuenta"))),
      bslib::card(bslib::card_header(L$h_daily), DT::DTOutput("t_acc"))
    ),
    bslib::nav_spacer(),
    bslib::nav_item(shiny::tags$span(class = "small text-muted", L$course))
  )
}

# ------------------------------------------------------------------
# Server
# ------------------------------------------------------------------

fmt_usd <- function(x) paste0("$", formatC(x, format = "f", digits = 0, big.mark = ","))
fmt_pct <- function(x, d = 1) paste0(formatC(100 * x, format = "f", digits = d), "%")

kpi_html <- function(va, vb, na, nb, colb = COL_BEN) {
  shiny::tagList(
    shiny::tags$div(style = paste0("color:", COL_EST, ";font-size:0.75rem;font-weight:600"), na),
    shiny::tags$div(va),
    shiny::tags$div(class = "small text-muted", style = "font-size:0.85rem",
             shiny::tags$span(style = paste0("color:", colb, ";font-weight:600"), nb), " ", vb)
  )
}

server_bkt <- function(datos, L) {
  function(input, output, session) {

    # read-only viewer: data comes fixed from app_bkt() / dashboard_bkt()
    r <- shiny::reactive(analizar_bkt(datos))

    shiny::observe({
      syms <- colnames(r()$a$price)
      shiny::updateSelectInput(session, "tr_sym", choices = c(stats::setNames("all", L$all), syms))
    })

    output$info_datos <- shiny::renderUI({
      x <- r()
      desc <- if (is.na(x$description)) L$demo_desc else x$description
      fila <- function(et, val) shiny::tags$tr(shiny::tags$td(class = "text-muted pe-3", et), shiny::tags$td(val))
      shiny::tagList(
        if (nzchar(desc)) shiny::tags$p(class = "small text-muted", desc),
        shiny::tags$table(class = "small", style = "width:100%",
          fila(L$strategy, shiny::tags$b(style = paste0("color:", COL_EST), x$a$name)),
          fila(L$benchmark, shiny::tags$b(style = paste0("color:", COL_BEN), x$b$name)),
          fila(L$assets, paste(colnames(x$a$price), collapse = ", ")),
          fila(L$from, format(min(x$fechas))),
          fila(L$to, format(max(x$fechas))),
          fila(L$days, length(x$fechas))))
    })
    output$param <- shiny::renderTable({
      p <- r()$a$param
      df <- data.frame(c(L$init_eq, L$interest, L$fee, L$adv),
                       c(fmt_usd(p$initEq), fmt_pct(p$interest, 2),
                         fmt_pct(p$transaction.fee, 2), fmt_pct(p$advisory.fee, 2)))
      names(df) <- c(L$param, L$value)
      df
    }, spacing = "xs", width = "100%")

    # ---- Summary
    output$kpi_eq <- shiny::renderUI({ x <- r()
      kpi_html(fmt_usd(tail(x$eq_a, 1)), fmt_usd(tail(x$eq_b, 1)), x$a$name, x$b$name) })
    output$kpi_ret <- shiny::renderUI({ p <- r()$perf
      kpi_html(paste0(sprintf("%.2f", p[1, 1]), "%"), paste0(sprintf("%.2f", p[1, 2]), "%"),
               colnames(p)[1], colnames(p)[2]) })
    output$kpi_sharpe <- shiny::renderUI({ p <- r()$perf
      kpi_html(sprintf("%.2f", p[3, 1]), sprintf("%.2f", p[3, 2]), colnames(p)[1], colnames(p)[2]) })
    output$kpi_dd <- shiny::renderUI({ x <- r()
      kpi_html(fmt_pct(min(x$dd_a)), fmt_pct(min(x$dd_b)), x$a$name, x$b$name) })

    output$p_equity <- plotly::renderPlotly(g_equity(r(), L))
    output$rel_tit <- shiny::renderText(paste0(L$h_rel, ": ", r()$a$name, " / ", r()$b$name))
    output$p_rel <- plotly::renderPlotly(g_relativo(r(), L))
    output$t_perf <- shiny::renderTable({
      p <- r()$perf
      filas <- rownames(p)
      if (!is.null(L$perf_rows)) filas <- L$perf_rows
      df <- cbind(filas, as.data.frame(round(p, 2)))
      names(df)[1] <- L$measure
      df
    }, width = "100%")
    output$t_stat_corta <- shiny::renderTable({
      s <- r()$tr_a$stat
      filas <- intersect(c("Net_Profit", "Fee", "num_trades", "prof_trades", "avg_win_trades",
                           "avg_loss_trades", "mean_mae", "mean_mfe", "mean_duration"), rownames(s))
      df <- data.frame(filas, round(s[filas, 1], 2))
      names(df) <- c(L$measure, L$value)
      df
    }, width = "100%")

    # ---- Drawdowns
    output$p_dd <- plotly::renderPlotly(g_drawdown(r(), L))
    tabla_dd <- function(t) {
      t <- t$draw
      if (is.null(t) || !nrow(t)) return(stats::setNames(data.frame(L$no_dd), ""))
      t <- head(t, 5)
      t$From <- format(as.Date(t$From)); t$To <- format(as.Date(t$To))
      t$Recovery <- as.integer(t$Recovery)
      names(t) <- L$dd_cols
      t
    }
    output$dd_tit_a <- shiny::renderText(paste(L$top_dd, "\u00b7", r()$a$name))
    output$dd_tit_b <- shiny::renderText(paste(L$top_dd, "\u00b7", r()$b$name))
    output$t_dd_a <- shiny::renderTable(tabla_dd(r()$dd_tab_a), width = "100%")
    output$t_dd_b <- shiny::renderTable(tabla_dd(r()$dd_tab_b), width = "100%")

    # ---- Trades
    trades_f <- shiny::reactive({
      tr <- r()$tr_a$trades
      if (is.null(tr) || !nrow(tr)) return(tr)
      if (!is.null(input$tr_sym) && input$tr_sym != "all") tr <- tr[tr$symbol == input$tr_sym, ]
      if (input$tr_res == "pos") tr <- tr[tr$net.result >= 0, ]
      if (input$tr_res == "neg") tr <- tr[tr$net.result < 0, ]
      tr
    })
    output$p_maemfe <- plotly::renderPlotly({ shiny::req(nrow(trades_f()) > 0); g_mae_mfe(trades_f(), L) })
    output$p_dur <- plotly::renderPlotly({ shiny::req(nrow(trades_f()) > 0); g_duracion(trades_f(), L) })
    output$p_precio <- plotly::renderPlotly({
      sym <- if (is.null(input$tr_sym) || input$tr_sym == "all") colnames(r()$a$price)[1] else input$tr_sym
      g_precio_trades(r(), sym, L)
    })
    output$t_trades <- DT::renderDT({
      tr <- trades_f(); shiny::req(nrow(tr) > 0)
      tr <- tr[, c("symbol", "type", "qty", "open.day", "close.day", "open.price",
                   "close.price", "gross.result", "fee", "net.result", "perform",
                   "mae", "mfe", "duration")]
      names(tr) <- L$tr_cols
      DT::datatable(tr, rownames = FALSE, filter = "none",
                options = list(pageLength = 10, dom = "tip", scrollX = TRUE, language = L$dt)) |>
        DT::formatRound(L$tr_cols[6:10], 2) |>
        DT::formatPercentage(L$tr_cols[11:13], 2) |>
        DT::formatStyle(L$tr_cols[10], color = DT::styleInterval(0, c(COL_NEG, COL_POS)), fontWeight = "600") |>
        DT::formatStyle(L$tr_cols[4:5], whiteSpace = "nowrap")
    })
    output$t_stat <- shiny::renderTable({
      s <- r()$tr_a$stat
      df <- cbind(rownames(s), as.data.frame(round(s, 2)))
      names(df)[1] <- L$measure
      df
    }, width = "100%")

    # ---- Positions and account
    output$p_pos <- plotly::renderPlotly(g_posiciones(r(), L))
    output$p_aportes <- plotly::renderPlotly(g_aportes(r(), L))
    output$t_cuenta <- shiny::renderTable({
      v <- cuenta_resumen(r()$acc, L)
      df <- data.frame(names(v), formatC(v, format = "f", digits = 2, big.mark = ","),
                       fmt_pct(v / v[1], 2))
      names(df) <- c(L$concept, "USD", L$pct_init)
      df
    }, width = "100%", align = "lrr")
    output$t_acc <- DT::renderDT({
      ac <- r()$acc
      df <- data.frame(format(index(ac)), round(coredata(ac), 2), check.names = FALSE)
      names(df)[1] <- L$date
      DT::datatable(df[nrow(df):1, ], rownames = FALSE,
                options = list(pageLength = 10, dom = "tip", scrollX = TRUE, language = L$dt)) |>
        DT::formatStyle(L$date, whiteSpace = "nowrap")
    })
  }
}

# Builds the Shiny app. datos = list(strategy, benchmark, description).
app_bkt <- function(datos, lang = "en") {
  L <- textos(lang)
  shiny::shinyApp(ui_bkt(L), server_bkt(datos, L))
}
