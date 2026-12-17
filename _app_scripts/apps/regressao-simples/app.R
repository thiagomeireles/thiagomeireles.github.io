# =============================================================================
# Script:  app.R (tópico Regressão linear simples)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-17
#
# Entrada:
#   - _app_scripts/apps/comum/utilitarios.R
#   - _app_scripts/apps/regressao-simples/modulos/dados.R
#   - _app_scripts/apps/regressao-simples/modulos/mod_*.R
# Saída:
#   - aplicativo Shiny (publicado no Space do Hugging Face em /regressao-simples/
#     e, em inglês, em /en/simple-regression/)
# =============================================================================

# Este arquivo roda no Shiny Server, montado por _app_scripts/hf-space/montar_apps.R. Não
# limpa a sessão nem usa here/pacman: os caminhos são relativos à pasta do app.
options(scipen = 999)

pasta_comum <- if (dir.exists("comum")) "comum" else file.path("..", "comum")

modulos <- sort(list.files("modulos", pattern = "\\.R$", full.names = TRUE))
modulos <- c(modulos[basename(modulos) == "dados.R"], modulos[basename(modulos) != "dados.R"])

c(list.files(pasta_comum, pattern = "\\.R$", full.names = TRUE), modulos) |>
  purrr::walk(source)

ui <- pagina_tema(
  titulo = tr("Regressão linear simples", "Simple linear regression"),
  versao = tr("0.2 (dezembro de 2026)", "0.2 (December 2026)"),
  descricao = tr(
    paste(
      "Como ajustar, testar e diagnosticar uma regressão linear simples por mínimos quadrados ordinários (MQO):",
      "geometria dos resíduos verticais versus horizontais (regressão de Y em X vs. X em Y), centro de gravidade",
      "(x̄, ȳ), reta pela origem e coeficiente de determinação R²; testes t (incluindo H₀: β = β₀) e F da ANOVA da",
      "regressão (F = t²), intervalos de confiança para E(Y | X = z) versus intervalos de predição individual e",
      "bandas simultâneas de Bonferroni e Scheffé; diagnóstico de resíduos padronizados e estudentizados, gráfico",
      "Q-Q normal, formas funcionais logarítmicas (elasticidades e semielasticidades), alavancagem, distância de",
      "Cook e alternativas resistentes e robustas (reta de três grupos de medianas, LAD e M-estimador de Huber).",
      "O menu \"Para ir além\" apresenta a regressão como melhor aproximação linear MMSE da função de esperança",
      "condicional (CEF), compara erros-padrão de Eicker-Huber-White (HC₀–HC₃ e regra máx(HC₂, MQO)) por simulação",
      "Monte Carlo, testa heterocedasticidade via Breusch-Pagan e White e examina falhas de identificação por viés",
      "de variável omitida (OVB) e erro clássico de medida em X (EIV). O conteúdo segue Morettin e Bussab",
      "(Estatística Básica, cap. 16) e Agresti e Finlay (Statistical Methods for the Social Sciences, caps. 9, 10,",
      "11 e 14), com Wooldridge (Introductory Econometrics, caps. 2 e 8), Angrist e Pischke (Mostly Harmless",
      "Econometrics, caps. 3 e 8), Casella e Berger (Statistical Inference, caps. 11 e 12), Galton (1886), Scheffé",
      "(1953), Huber (1964, 1967), Eicker (1967), Cook (1977), Breusch e Pagan (1979), White (1980a, 1980b),",
      "Koenker (1981), Hoaglin, Mosteller e Tukey (1983), Graedel e Kleiner (1985), MacKinnon e White (1985),",
      "Moulton (1986), Chesher e Jewitt (1987) e Draper e Smith (1998) no aprofundamento."
    ),
    paste(
      "How to fit, test and diagnose a simple linear regression by ordinary least squares (OLS): geometry of",
      "vertical versus horizontal residuals (Y-on-X vs. X-on-Y regression), sample center of gravity (x̄, ȳ),",
      "regression through the origin and coefficient of determination R²; t tests (including general H₀: β = β₀)",
      "and the regression ANOVA F test (F = t²), confidence intervals for E(Y | X = z) versus individual prediction",
      "intervals and Bonferroni and Scheffé simultaneous bands; standardized and studentized residual diagnostics,",
      "normal Q-Q plots, logarithmic functional forms (elasticities and semi-elasticities), leverage, Cook's",
      "distance and resistant and robust alternatives (three-group median line, LAD and Huber's M-estimator). The",
      "\"Going further\" menu frames regression as the MMSE best linear approximation to the conditional expectation",
      "function (CEF), compares Eicker-Huber-White standard errors (HC₀–HC₃ and the max(HC₂, OLS) rule) via Monte",
      "Carlo simulation, runs Breusch-Pagan and White heteroscedasticity tests, and examines identification failures",
      "from omitted variable bias (OVB) and classical errors-in-variables (EIV). Content follows Morettin and Bussab",
      "(Estatística Básica, ch. 16) and Agresti and Finlay (Statistical Methods for the Social Sciences, chs. 9, 10,",
      "11 and 14), with Wooldridge (Introductory Econometrics, chs. 2 and 8), Angrist and Pischke (Mostly Harmless",
      "Econometrics, chs. 3 and 8), Casella and Berger (Statistical Inference, chs. 11 and 12), Galton (1886),",
      "Scheffé (1953), Huber (1964, 1967), Eicker (1967), Cook (1977), Breusch and Pagan (1979), White (1980a,",
      "1980b), Koenker (1981), Hoaglin, Mosteller and Tukey (1983), Graedel and Kleiner (1985), MacKinnon and White",
      "(1985), Moulton (1986), Chesher and Jewitt (1987) and Draper and Smith (1998) in the advanced material."
    )
  ),
  referencias = list(
    referencia_livro("Agresti, A., & Finlay, B.", 2009, "Statistical methods for the social sciences", "Pearson Prentice Hall", edicao = 4),
    referencia_livro("Angrist, J. D., & Pischke, J.-S.", 2009, "Mostly harmless econometrics: An empiricist's companion", "Princeton University Press"),
    referencia_artigo(
      "Breusch, T. S., & Pagan, A. R.", 1979,
      "A simple test for heteroscedasticity and random coefficient variation",
      "Econometrica", 47, "1287–1294", numero = 5,
      doi = "10.2307/1911963"
    ),
    referencia_livro("Casella, G., & Berger, R. L.", 2002, "Statistical inference", "Duxbury", edicao = 2),
    referencia_artigo(
      "Chesher, A., & Jewitt, I.", 1987,
      "The bias of a heteroskedasticity consistent covariance matrix estimator",
      "Econometrica", 55, "1217–1222", numero = 5,
      doi = "10.2307/1911269"
    ),
    referencia_artigo(
      "Cook, R. D.", 1977,
      "Detection of influential observation in linear regression",
      "Technometrics", 19, "15–18", numero = 1,
      doi = "10.1080/00401706.1977.10489493"
    ),
    referencia_livro("Draper, N. R., & Smith, H.", 1998, "Applied regression analysis", "Wiley", edicao = 3),
    referencia_artigo(
      "Eicker, F.", 1967,
      "Limit theorems for regressions with unequal and dependent errors",
      "Proceedings of the Fifth Berkeley Symposium on Mathematical Statistics and Probability", 1, "59–82"
    ),
    referencia_artigo(
      "Galton, F.", 1886,
      "Regression towards mediocrity in hereditary stature",
      "The Journal of the Anthropological Institute of Great Britain and Ireland", 15, "246–263",
      doi = "10.2307/2841583"
    ),
    referencia_capitulo(
      "Graedel, T. E., & Kleiner, B.", 1985,
      "Exploratory analysis of atmospheric data",
      "A. H. Murphy & R. W. Katz",
      "Probability, statistics, and decision making in the atmospheric sciences",
      "1–43", "Westview Press"
    ),
    referencia_livro("Hoaglin, D. C., Mosteller, F., & Tukey, J. W.", 1983, "Understanding robust and exploratory data analysis", "Wiley"),
    referencia_artigo(
      "Huber, P. J.", 1964,
      "Robust estimation of a location parameter",
      "The Annals of Mathematical Statistics", 35, "73–101", numero = 1,
      doi = "10.1214/aoms/1177703732"
    ),
    referencia_artigo(
      "Huber, P. J.", 1967,
      "The behavior of maximum likelihood estimates under nonstandard conditions",
      "Proceedings of the Fifth Berkeley Symposium on Mathematical Statistics and Probability", 1, "221–233"
    ),
    referencia_artigo(
      "Koenker, R.", 1981,
      "A note on studentizing a test for heteroscedasticity",
      "Journal of Econometrics", 17, "107–112", numero = 1,
      doi = "10.1016/0304-4076(81)90062-2"
    ),
    referencia_artigo(
      "MacKinnon, J. G., & White, H.", 1985,
      "Some heteroskedasticity-consistent covariance matrix estimators with improved finite sample properties",
      "Journal of Econometrics", 29, "305–325", numero = 3,
      doi = "10.1016/0304-4076(85)90158-7"
    ),
    referencia_livro("Morettin, P. A., & Bussab, W. O.", 2010, "Estatística básica", "Saraiva", edicao = 6),
    referencia_artigo(
      "Moulton, B. R.", 1986,
      "Random group effects and the precision of regression estimates",
      "Journal of Econometrics", 32, "385–397", numero = 3,
      doi = "10.1016/0304-4076(86)90021-7"
    ),
    referencia_artigo(
      "Scheffé, H.", 1953,
      "A method for judging all contrasts in the analysis of variance",
      "Biometrika", 40, "87–110", numero = "1–2",
      doi = "10.1093/biomet/40.1-2.87"
    ),
    referencia_artigo(
      "White, H.", "1980a",
      "A heteroskedasticity-consistent covariance matrix estimator and a direct test for heteroskedasticity",
      "Econometrica", 48, "817–838", numero = 4,
      doi = "10.2307/1912934"
    ),
    referencia_artigo(
      "White, H.", "1980b",
      "Using least squares to approximate unknown regression functions",
      "International Economic Review", 21, "149–170", numero = 1,
      doi = "10.2307/2526224"
    ),
    referencia_livro("Wooldridge, J. M.", 2013, "Introductory econometrics: A modern approach", "South-Western Cengage Learning", edicao = 5)
  ),
  bslib::nav_panel(
    tr("Mínimos quadrados e R²", "Least squares and R²"),
    value = "mqo",
    shiny::tags$style(".tabela-app th { text-transform: none; }"),
    mod_mqo_ui("mqo")
  ),
  bslib::nav_panel(
    tr("Inferência e predição", "Inference and prediction"),
    value = "inferencia_pred",
    mod_inferencia_pred_ui("inferencia_pred")
  ),
  bslib::nav_panel(
    tr("Diagnóstico e robustez", "Diagnostics and robustness"),
    value = "residuos",
    mod_residuos_ui("residuos")
  ),
  bslib::nav_menu(
    tr("Para ir além", "Going further"),
    bslib::nav_panel(
      tr("CEF, causalidade e erros robustos", "CEF, causality and robust SEs"),
      value = "alem_reg",
      mod_alem_reg_ui("alem_reg")
    )
  )
)

server <- function(input, output, session) {
  modo <- modo_app(input)
  reg_reativa <- shiny::reactiveVal(NULL)

  mod_mqo_server("mqo", modo, reg_reativa)
  mod_inferencia_pred_server("inferencia_pred", modo, reg_reativa)
  mod_residuos_server("residuos", modo, reg_reativa)
  mod_alem_reg_server("alem_reg", modo)
}

shiny::shinyApp(ui, server)
