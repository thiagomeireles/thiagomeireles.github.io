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
#   - aplicativo Shiny (Space do Hugging Face; telas cheias em apps/series-temporais/ e apps/en/time-series/)
# =============================================================================

options(scipen = 999)

pasta_comum <- if (dir.exists("comum")) "comum" else file.path("..", "comum")

modulos <- sort(list.files("modulos", pattern = "\\.R$", full.names = TRUE))
modulos <- c(modulos[basename(modulos) == "dados.R"], modulos[basename(modulos) != "dados.R"])

c(list.files(pasta_comum, pattern = "\\.R$", full.names = TRUE), modulos) |>
  purrr::walk(source)

ui <- pagina_tema(
  titulo = tr("Séries temporais e autocorrelação", "Time series and autocorrelation"),
  versao = tr("0.3 (dezembro de 2026)", "0.3 (December 2026)"),
  descricao = tr(
    paste(
      "Em dados ordenados cronologicamente, observações sucessivas carregam memória temporal e raramente constituem realizações",
      "independentes. Este aplicativo examina como especificar, diagnosticar e estimar regressões de séries temporais: controle de",
      "tendências (linear, quadrática e exponencial em log) e sazonalidade via equivalência de Frisch-Waugh-Lovell, cálculo do R²",
      "líquido sobre a resposta sem tendência e modelos de defasagens distribuídas finitas (FDL) com propensão de impacto e propensão",
      "de longo prazo (LRP); distinção entre dependência fraca I(0) (AR(1) e MA(1)), estacionariedade em tendência e passeios aleatórios",
      "I(1), leitura de ACF/PACF, diagnóstico de ρ̂₁ antes e após remoção de tendência, testes de raiz unitária Dickey-Fuller (DF/ADF)",
      "e regressão espúria corrigida por primeiras diferenças; consequências da correlação serial sob exogeneidade estrita,",
      "retroalimentação futura e variável dependente defasada (yₜ₋₁), testes de Durbin-Watson, Durbin geral, Breusch-Godfrey e",
      "Ljung-Box, estimação por FGLS (Prais-Winsten e Cochrane-Orcutt), erros-padrão robustos HAC (Newey-West) e especificação",
      "dinamicamente completa. O menu \"Para ir além\" reúne cointegração (Engle-Granger e DOLS) e modelo de correção de erro (ECM),",
      "agrupamento de volatilidade ARCH(1) e previsão fora da amostra (recursiva versus direta, RMSE e MAE), ainda que capacidade",
      "preditiva não estabeleça causalidade estrutural sem desenho de identificação. O conteúdo segue Wooldridge (Introductory",
      "Econometrics, caps. 10, 11, 12 e 18) e Yuksel e Aydede (Causal Inference and Machine Learning, s.d., caps. 28 e 29), com pontes",
      "para Morettin e Bussab (2010, cap. 16), Angrist e Pischke (2009, cap. 8), Frisch e Waugh (1933), Cochrane e Orcutt (1949),",
      "Durbin e Watson (1950, 1951), Prais e Winsten (1954), Lovell (1963), Granger (1969), Durbin (1970), Granger e Newbold (1974),",
      "Breusch (1978), Godfrey (1978), Ljung e Box (1978), Dickey e Fuller (1979), Engle (1982), Engle e Granger (1987),",
      "Newey e West (1987), Kwiatkowski et al. (1992), Davidson e MacKinnon (1993), Stock e Watson (1993), Bertrand et al. (2004)",
      "e Taieb e Hyndman (2012)."
    ),
    paste(
      "In chronologically ordered data, successive observations carry temporal memory and rarely behave as independent draws.",
      "This app examines how to specify, diagnose and estimate time series regressions: controlling trends (linear, quadratic and",
      "exponential in logs) and seasonality via Frisch-Waugh-Lovell equivalence, computing detrended R² on the filtered outcome and",
      "estimating finite distributed lag (FDL) models with impact and long-run propensities (LRP); distinguishing I(0) weak dependence",
      "(AR(1) and MA(1)), trend-stationarity and I(1) random walks, reading ACF/PACF correlograms, comparing raw versus detrended ρ̂₁,",
      "running Dickey-Fuller (DF/ADF) unit root tests and fixing spurious regressions via first differences; evaluating serial",
      "correlation under strict exogeneity, future feedback and lagged dependent variables (yₜ₋₁), testing with Durbin-Watson,",
      "Durbin's general t, Breusch-Godfrey and Ljung-Box, and comparing FGLS (Prais-Winsten and Cochrane-Orcutt), HAC (Newey-West)",
      "standard errors and dynamically complete specifications. The \"Going further\" menu covers cointegration (Engle-Granger and",
      "DOLS) with error correction models (ECM), ARCH(1) volatility clustering and out-of-sample forecasting (recursive versus direct,",
      "RMSE and MAE), although predictive accuracy does not establish structural causality without an identification design. Content",
      "follows Wooldridge (Introductory Econometrics, chs. 10, 11, 12 and 18) and Yuksel and Aydede (Causal Inference and Machine",
      "Learning, n.d., chs. 28 and 29), with bridges to Morettin and Bussab (2010, ch. 16), Angrist and Pischke (2009, ch. 8),",
      "Frisch and Waugh (1933), Cochrane and Orcutt (1949), Durbin and Watson (1950, 1951), Prais and Winsten (1954), Lovell (1963),",
      "Granger (1969), Durbin (1970), Granger and Newbold (1974), Breusch (1978), Godfrey (1978), Ljung and Box (1978),",
      "Dickey and Fuller (1979), Engle (1982), Engle and Granger (1987), Newey and West (1987), Kwiatkowski et al. (1992),",
      "Davidson and MacKinnon (1993), Stock and Watson (1993), Bertrand et al. (2004) and Taieb and Hyndman (2012)."
    )
  ),
  referencias = list(
    referencia_livro("Angrist, J. D., & Pischke, J.-S.", 2009, "Mostly harmless econometrics: An empiricist's companion", "Princeton University Press"),
    referencia_artigo(
      "Bertrand, M., Duflo, E., & Mullainathan, S.", 2004,
      "How much should we trust differences-in-differences estimates?",
      "The Quarterly Journal of Economics", 119, "249–275", numero = 1,
      doi = "10.1162/003355304772839588"
    ),
    referencia_artigo(
      "Breusch, T. S.", 1978,
      "Testing for autocorrelation in dynamic linear models",
      "Australian Economic Papers", 17, "334–355", numero = 31,
      doi = "10.1111/j.1467-8454.1978.tb00635.x"
    ),
    referencia_artigo(
      "Cochrane, D., & Orcutt, G. H.", 1949,
      "Application of least squares regression to relationships containing auto-correlated error terms",
      "Journal of the American Statistical Association", 44, "32–61", numero = 245,
      doi = "10.1080/01621459.1949.10483290"
    ),
    referencia_livro("Davidson, R., & MacKinnon, J. G.", 1993, "Estimation and inference in econometrics", "Oxford University Press"),
    referencia_artigo(
      "Dickey, D. A., & Fuller, W. A.", 1979,
      "Distribution of the estimators for autoregressive time series with a unit root",
      "Journal of the American Statistical Association", 74, "427–431", numero = 366,
      doi = "10.1080/01621459.1979.10482531"
    ),
    referencia_artigo(
      "Durbin, J.", 1970,
      "Testing for serial correlation in least-squares regression when some of the regressors are lagged dependent variables",
      "Econometrica", 38, "410–421", numero = 3,
      doi = "10.2307/1909547"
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
      "Frisch, R., & Waugh, F. V.", 1933,
      "Partial time regressions as compared with individual trends",
      "Econometrica", 1, "387–401", numero = 4,
      doi = "10.2307/1907330"
    ),
    referencia_artigo(
      "Godfrey, L. G.", 1978,
      "Testing against general autoregressive and moving average error models when the regressors include lagged dependent variables",
      "Econometrica", 46, "1293–1301", numero = 6,
      doi = "10.2307/1913829"
    ),
    referencia_artigo(
      "Granger, C. W. J.", 1969,
      "Investigating causal relations by econometric models and cross-spectral methods",
      "Econometrica", 37, "424–438", numero = 3,
      doi = "10.2307/1912791"
    ),
    referencia_artigo(
      "Granger, C. W. J., & Newbold, P.", 1974,
      "Spurious regressions in econometrics",
      "Journal of Econometrics", 2, "111–120", numero = 2,
      doi = "10.1016/0304-4076(74)90034-7"
    ),
    referencia_artigo(
      "Kwiatkowski, D., Phillips, P. C. B., Schmidt, P., & Shin, Y.", 1992,
      "Testing the null hypothesis of stationarity against the alternative of a unit root: How sure are we that economic time series have a unit root?",
      "Journal of Econometrics", 54, "159–178", numero = "1–3",
      doi = "10.1016/0304-4076(92)90104-Y"
    ),
    referencia_artigo(
      "Ljung, G. M., & Box, G. E. P.", 1978,
      "On a measure of lack of fit in time series models",
      "Biometrika", 65, "297–303", numero = 2,
      doi = "10.1093/biomet/65.2.297"
    ),
    referencia_artigo(
      "Lovell, M. C.", 1963,
      "Seasonal adjustment of economic time series and multiple regression analysis",
      "Journal of the American Statistical Association", 58, "993–1010", numero = 304,
      doi = "10.1080/01621459.1963.10480682"
    ),
    referencia_livro("Morettin, P. A., & Bussab, W. O.", 2010, "Estatística básica", "Saraiva", edicao = 6),
    referencia_artigo(
      "Newey, W. K., & West, K. D.", 1987,
      "A simple, positive semi-definite, heteroskedasticity and autocorrelation consistent covariance matrix",
      "Econometrica", 55, "703–708", numero = 3,
      doi = "10.2307/1913610"
    ),
    referencia_livro(
      "Prais, S. J., & Winsten, C. B.", 1954,
      "Trend estimators and serial correlation (Cowles Commission Discussion Paper No. 383)",
      "Cowles Commission for Research in Economics"
    ),
    referencia_artigo(
      "Stock, J. H., & Watson, M. W.", 1993,
      "A simple estimator of cointegrating vectors in higher order integrated systems",
      "Econometrica", 61, "783–820", numero = 4,
      doi = "10.2307/2951763"
    ),
    referencia_livro(
      "Taieb, S. B., & Hyndman, R. J.", 2012,
      "Recursive and direct multi-step forecasting: The best of both worlds (Working Paper No. 19/12)",
      "Monash University, Department of Econometrics and Business Statistics"
    ),
    referencia_livro("Wooldridge, J. M.", 2013, "Introductory econometrics: A modern approach", "South-Western Cengage Learning", edicao = 5),
    referencia_livro("Yuksel, M., & Aydede, Y.", tr("s.d.", "n.d."), "Causal inference and machine learning: In economics, social, and health sciences", url = "https://www.causalmlbook.com")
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
