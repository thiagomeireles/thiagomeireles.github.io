# =============================================================================
# Script:  app.R (tópico Séries temporais e autocorrelação)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-28
#
# Entrada:
#   - _app_scripts/apps/comum/utilitarios.R
#   - _app_scripts/apps/series-temporais/modulos/dados.R
#   - _app_scripts/apps/series-temporais/modulos/mod_*.R
# Saída:
#   - aplicativo Shiny (em desenvolvimento local; ainda não publicado)
# =============================================================================

options(scipen = 999)

pasta_comum <- if (dir.exists("comum")) "comum" else file.path("..", "comum")

modulos <- sort(list.files("modulos", pattern = "\\.R$", full.names = TRUE))
modulos <- c(modulos[basename(modulos) == "dados.R"], modulos[basename(modulos) != "dados.R"])

c(list.files(pasta_comum, pattern = "\\.R$", full.names = TRUE), modulos) |>
  purrr::walk(source)

ui <- pagina_tema(
  titulo = tr("Séries temporais e autocorrelação", "Time series and autocorrelation"),
  versao = tr("0.1 (dezembro de 2026)", "0.1 (December 2026)"),
  descricao = tr(
    paste(
      "Como especificar, diagnosticar e estimar modelos de regressão com dados ordenados no tempo: decomposição de",
      "tendência e sazonalidade, regressão com controles temporais e R² líquido de tendência, modelos de defasagens",
      "distribuídas finitas (FDL) com propensão de impacto e propensão de longo prazo (LRP); estacionariedade,",
      "dependência fraca (AR(1) e MA(1)) versus passeio aleatório I(1), função de autocorrelação (ACF) e autocorrelação",
      "parcial (PACF), testes Dickey-Fuller (DF/ADF) e o problema da regressão espúria corrigido por primeiras",
      "diferenças; consequências da correlação serial nos erros, testes de Durbin-Watson, Breusch-Godfrey e Ljung-Box,",
      "estimação por FGLS (Prais-Winsten e Cochrane-Orcutt) e erros-padrão robustos HAC (Newey-West). O menu \"Para ir além\"",
      "aborda cointegração (Engle-Granger) e modelo de correção de erro (ECM), agrupamento de volatilidade ARCH(1) e",
      "avaliação de previsão fora da amostra (RMSE e MAE). O conteúdo segue Wooldridge (Introductory Econometrics,",
      "caps. 10, 11, 12 e 18) e Yuksel e Aydede (Causal Inference and Machine Learning, cap. 28), com Granger e Newbold",
      "(1974), Dickey e Fuller (1979), Engle (1982), Engle e Granger (1987), Durbin e Watson (1950, 1951), Ljung e Box",
      "(1978) e Newey e West (1987)."
    ),
    paste(
      "How to specify, diagnose and estimate regression models with time-ordered data: trend and seasonality",
      "decomposition, regression with time controls and detrended R², finite distributed lag (FDL) models with impact",
      "and long-run propensities (LRP); stationarity and weak dependence (AR(1) and MA(1)) versus I(1) random walks,",
      "autocorrelation (ACF) and partial autocorrelation (PACF) functions, Dickey-Fuller (DF/ADF) tests and the spurious",
      "regression problem fixed by first differencing; consequences of serial correlation in the errors, Durbin-Watson,",
      "Breusch-Godfrey and Ljung-Box tests, FGLS estimation (Prais-Winsten and Cochrane-Orcutt) and HAC (Newey-West)",
      "standard errors. The \"Going further\" menu covers cointegration (Engle-Granger) and error correction models (ECM),",
      "ARCH(1) volatility clustering and out-of-sample forecast evaluation (RMSE and MAE). Content follows Wooldridge",
      "(Introductory Econometrics, chs. 10, 11, 12 and 18) and Yuksel and Aydede (Causal Inference and Machine Learning,",
      "ch. 28), with Granger and Newbold (1974), Dickey and Fuller (1979), Engle (1982), Engle and Granger (1987),",
      "Durbin and Watson (1950, 1951), Ljung and Box (1978) and Newey and West (1987)."
    )
  ),
  referencias = list(
    referencia_artigo(
      "Dickey, D. A., & Fuller, W. A.", 1979,
      "Distribution of the estimators for autoregressive time series with a unit root",
      "Journal of the American Statistical Association", 74, "427–431", numero = 366,
      doi = "10.1080/01621459.1979.10482531"
    ),
    referencia_artigo(
      "Durbin, J., & Watson, G. S.", 1950,
      "Testing for serial correlation in least squares regression: I",
      "Biometrika", 37, "409–428", numero = "3/4",
      doi = "10.1093/biomet/37.3-4.409"
    ),
    referencia_artigo(
      "Durbin, J., & Watson, G. S.", 1951,
      "Testing for serial correlation in least squares regression: II",
      "Biometrika", 38, "159–177", numero = "1/2",
      doi = "10.1093/biomet/38.1-2.159"
    ),
    referencia_artigo(
      "Engle, R. F.", 1982,
      "Autoregressive conditional heteroscedasticity with estimates of the variance of United Kingdom inflation",
      "Econometrica", 50, "987–1007", numero = 4,
      doi = "10.2307/1912773"
    ),
    referencia_artigo(
      "Engle, R. F., & Granger, C. W. J.", 1987,
      "Co-integration and error correction: Representation, estimation, and testing",
      "Econometrica", 55, "251–276", numero = 2,
      doi = "10.2307/1913236"
    ),
    referencia_artigo(
      "Granger, C. W. J., & Newbold, P.", 1974,
      "Spurious regressions in econometrics",
      "Journal of Econometrics", 2, "111–120", numero = 2,
      doi = "10.1016/0304-4076(74)90034-7"
    ),
    referencia_artigo(
      "Ljung, G. M., & Box, G. E. P.", 1978,
      "On a measure of lack of fit in time series models",
      "Biometrika", 65, "297–303", numero = 2,
      doi = "10.1093/biomet/65.2.297"
    ),
    referencia_artigo(
      "Newey, W. K., & West, K. D.", 1987,
      "A simple, positive semi-definite, heteroskedasticity and autocorrelation consistent covariance matrix",
      "Econometrica", 55, "703–708", numero = 3,
      doi = "10.2307/1913610"
    ),
    referencia_livro("Wooldridge, J. M.", 2013, "Introductory econometrics: A modern approach", "South-Western Cengage Learning", edicao = 5),
    referencia_livro("Yuksel, M., & Aydede, Y.", 2026, "Causal inference and machine learning: In economics, social, and health sciences", NULL, url = "https://www.causalmlbook.com")
  ),
  bslib::nav_panel(
    tr("Tendência, sazonalidade e FDL", "Trend, seasonality & FDL"),
    value = "tendencia_fdl",
    shiny::tags$style(".tabela-app th { text-transform: none; }"),
    mod_tendencia_fdl_ui("tendencia_fdl")
  ),
  bslib::nav_panel(
    tr("Estacionariedade e espúria", "Stationarity & spurious"),
    value = "estacionariedade_espuria",
    mod_estacionariedade_espuria_ui("estacionariedade_espuria")
  ),
  bslib::nav_panel(
    tr("Correlação serial e HAC", "Serial correlation & HAC"),
    value = "correlacao_serial",
    mod_correlacao_serial_ui("correlacao_serial")
  ),
  bslib::nav_menu(
    tr("Para ir além", "Going further"),
    bslib::nav_panel(
      tr("Cointegração, ARCH e previsão", "Cointegration, ARCH & forecast"),
      value = "alem_series",
      mod_alem_series_ui("alem_series")
    )
  )
)

server <- function(input, output, session) {
  modo <- modo_app(input)

  mod_tendencia_fdl_server("tendencia_fdl", modo)
  mod_estacionariedade_espuria_server("estacionariedade_espuria", modo)
  mod_correlacao_serial_server("correlacao_serial", modo)
  mod_alem_series_server("alem_series", modo)
}

shiny::shinyApp(ui, server)
