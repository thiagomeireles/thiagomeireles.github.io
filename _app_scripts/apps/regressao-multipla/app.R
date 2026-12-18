# =============================================================================
# Script:  app.R (tópico Regressão linear múltipla)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-18
#
# Entrada:
#   - _app_scripts/apps/comum/utilitarios.R
#   - _app_scripts/apps/regressao-multipla/modulos/dados.R
#   - _app_scripts/apps/regressao-multipla/modulos/mod_*.R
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
  titulo = tr("Regressão linear múltipla", "Multiple linear regression"),
  versao = tr("0.3 (dezembro de 2026)", "0.3 (December 2026)"),
  descricao = tr(
    paste(
      "Como especificar, estimar e diagnosticar modelos de regressão linear múltipla por mínimos quadrados ordinários (MQO):",
      "efeitos parciais ceteris paribus, decomposição de Frisch-Waugh-Lovell (gráfico de regressão parcial), viés de variável",
      "omitida (OVB), associações espúrias, relações mascaradas e paradoxo de Simpson; inferência sob MLR.1–MLR.6, testes t",
      "individuais, R² versus R² ajustado, combinações lineares de parâmetros e testes F de exclusão conjunta; diagnóstico",
      "de multicolinearidade (VIF e elipse amostral), alavancagem, distância de Cook e formas não lineares (quadrática e",
      "interação com centragem). O menu \"Para ir além\" aborda variáveis qualitativas (dummies, interações e teste de Chow),",
      "erros-padrão robustos HC₀–HC₃, bons controles versus maus controles e colisores, e seleção automática versus",
      "regularização Ridge. O conteúdo segue Agresti e Finlay (Statistical Methods for the Social Sciences, caps. 10, 11,",
      "13 e 14) e Wooldridge (Introductory Econometrics, caps. 3, 4, 6, 7, 8 e 9), com Angrist e Pischke (Mostly Harmless",
      "Econometrics, caps. 3 e 8), McElreath (Statistical Rethinking, caps. 5 e 6), Frisch e Waugh (1933), Lovell (1963),",
      "Chow (1960), Cook (1977), White (1980) e MacKinnon e White (1985)."
    ),
    paste(
      "How to specify, estimate and diagnose multiple linear regression models by ordinary least squares (OLS): ceteris",
      "paribus partial effects, Frisch-Waugh-Lovell decomposition (partial regression plot), omitted variable bias (OVB),",
      "spurious associations, masked relationships and Simpson's paradox; inference under MLR.1–MLR.6, individual t tests,",
      "R² versus adjusted R², linear combinations of parameters and joint exclusion F tests; multicollinearity diagnostics",
      "(VIF and sampling ellipse), leverage, Cook's distance and nonlinear specifications (quadratic terms and centered",
      "interactions). The \"Going further\" menu covers qualitative variables (dummies, interactions and Chow test),",
      "HC₀–HC₃ robust standard errors, good controls versus bad controls and colliders, and stepwise selection versus Ridge",
      "shrinkage. Content follows Agresti and Finlay (Statistical Methods for the Social Sciences, chs. 10, 11, 13 and 14)",
      "and Wooldridge (Introductory Econometrics, chs. 3, 4, 6, 7, 8 and 9), with Angrist and Pischke (Mostly Harmless",
      "Econometrics, chs. 3 and 8), McElreath (Statistical Rethinking, chs. 5 and 6), Frisch and Waugh (1933), Lovell (1963),",
      "Chow (1960), Cook (1977), White (1980) and MacKinnon and White (1985)."
    )
  ),
  referencias = list(
    referencia_livro("Agresti, A., & Finlay, B.", 2009, "Statistical methods for the social sciences", "Pearson Prentice Hall", edicao = 4),
    referencia_livro("Angrist, J. D., & Pischke, J.-S.", 2009, "Mostly harmless econometrics: An empiricist's companion", "Princeton University Press"),
    referencia_artigo(
      "Chow, G. C.", 1960,
      "Tests of equality between sets of coefficients in two linear regressions",
      "Econometrica", 28, "591–605", numero = 3,
      doi = "10.2307/1910133"
    ),
    referencia_artigo(
      "Cook, R. D.", 1977,
      "Detection of influential observation in linear regression",
      "Technometrics", 19, "15–18", numero = 1,
      doi = "10.1080/00401706.1977.10489493"
    ),
    referencia_artigo(
      "Frisch, R., & Waugh, F. V.", 1933,
      "Partial time regressions as compared with individual trends",
      "Econometrica", 1, "387–401", numero = 4,
      doi = "10.2307/1907330"
    ),
    referencia_artigo(
      "Lovell, M. C.", 1963,
      "Seasonal adjustment of economic time series and multiple regression analysis",
      "Journal of the American Statistical Association", 58, "993–1010", numero = 304,
      doi = "10.1080/01621459.1963.10480682"
    ),
    referencia_artigo(
      "MacKinnon, J. G., & White, H.", 1985,
      "Some heteroskedasticity-consistent covariance matrix estimators with improved finite sample properties",
      "Journal of Econometrics", 29, "305–325", numero = 3,
      doi = "10.1016/0304-4076(85)90158-7"
    ),
    referencia_livro("McElreath, R.", 2020, "Statistical rethinking: A Bayesian course with examples in R and Stan", "CRC Press", edicao = 2),
    referencia_artigo(
      "White, H.", 1980,
      "A heteroskedasticity-consistent covariance matrix estimator and a direct test for heteroskedasticity",
      "Econometrica", 48, "817–838", numero = 4,
      doi = "10.2307/1912934"
    ),
    referencia_livro("Wooldridge, J. M.", 2013, "Introductory econometrics: A modern approach", "South-Western Cengage Learning", edicao = 5)
  ),
  bslib::nav_panel(
    tr("Efeitos parciais e Frisch-Waugh", "Partial effects & Frisch-Waugh"),
    value = "parcial_fw",
    shiny::tags$style(".tabela-app th { text-transform: none; }"),
    mod_parcial_fw_ui("parcial_fw")
  ),
  bslib::nav_panel(
    tr("Inferência, R² e teste F", "Inference, R² & F test"),
    value = "inferencia_conjunta",
    mod_inferencia_conjunta_ui("inferencia_conjunta")
  ),
  bslib::nav_panel(
    tr("Multicolinearidade e diagnóstico", "Multicollinearity & diagnostics"),
    value = "multicolinearidade_diag",
    mod_multicolinearidade_diag_ui("multicolinearidade_diag")
  ),
  bslib::nav_menu(
    tr("Para ir além", "Going further"),
    bslib::nav_panel(
      tr("Dummies, HC, controles e Ridge", "Dummies, HC, controls & Ridge"),
      value = "alem_multipla",
      mod_alem_multipla_ui("alem_multipla")
    )
  )
)

server <- function(input, output, session) {
  modo <- modo_app(input)

  mod_parcial_fw_server("parcial_fw", modo)
  mod_inferencia_conjunta_server("inferencia_conjunta", modo)
  mod_multicolinearidade_diag_server("multicolinearidade_diag", modo)
  mod_alem_multipla_server("alem_multipla", modo)
}

shiny::shinyApp(ui, server)
