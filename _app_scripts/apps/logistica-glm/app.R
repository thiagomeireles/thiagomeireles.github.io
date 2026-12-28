# =============================================================================
# Script:  app.R (tópico Regressão logística, Poisson e GLMs)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-28
#
# Entrada:
#   - _app_scripts/apps/comum/utilitarios.R
#   - _app_scripts/apps/logistica-glm/modulos/dados.R
#   - _app_scripts/apps/logistica-glm/modulos/mod_*.R
# Saída:
#   - aplicativo Shiny (Space do Hugging Face; telas cheias em apps/logistica-glm/ e apps/en/logistic-glm/)
# =============================================================================

options(scipen = 999)

pasta_comum <- if (dir.exists("comum")) "comum" else file.path("..", "comum")

modulos <- sort(list.files("modulos", pattern = "\\.R$", full.names = TRUE))
modulos <- c(modulos[basename(modulos) == "dados.R"], modulos[basename(modulos) != "dados.R"])

c(list.files(pasta_comum, pattern = "\\.R$", full.names = TRUE), modulos) |>
  purrr::walk(source)

ui <- pagina_tema(
  titulo = tr("Regressão logística, Poisson e GLMs", "Logistic regression, Poisson and GLMs"),
  versao = tr("0.3 (dezembro de 2026)", "0.3 (December 2026)"),
  descricao = tr(
    paste(
      "Como especificar, estimar e interpretar modelos lineares generalizados (GLMs) para resposta binária e dados de contagem:",
      "comparação entre modelo de probabilidade linear (LPM com erros-padrão robustos HC₁), Logit e Probit, inclinação local βP(1 − P),",
      "regra β/4, razão de chances e^β, efeitos parciais na média (PEA) e efeitos parciais médios (APE); logística múltipla,",
      "testes de Wald (z²) e razão de verossimilhanças (−2 log ℓ), deviance G², resíduos padronizados, paradoxo de Simpson",
      "(UCBadmit), matriz de confusão, curva ROC, AUC e índice J de Youden; regressão de Poisson com exposição/offset, quase-máxima",
      "verossimilhança (QMLE com fator σ̂), Binomial Negativa (Gama-Poisson) e excesso de zeros (ZIP). O menu \"Para ir além\"",
      "reúne a família exponencial com as ligações logit, probit e log-log complementar, simulação preditiva a priori, o algoritmo",
      "Newton-Raphson/IRLS passo a passo, separação completa, efeito Hauck-Donner e regularização Cauchy(0, 2,5). O conteúdo segue",
      "Agresti e Finlay (Statistical Methods for the Social Sciences, caps. 8 e 15), Wooldridge (Introductory Econometrics,",
      "caps. 7, 8 e 17), Casella e Berger (Statistical Inference, caps. 3, 10 e 12), Gelman et al. (Bayesian Data Analysis, cap. 16)",
      "e McElreath (Statistical Rethinking, caps. 10–12), com pontes para Morettin e Bussab (Estatística Básica, caps. 6 e 11),",
      "Angrist e Pischke (2009), Lohr (1999), Lu e Lohr (2021), Yuksel e Aydede (s.d.), Youden (1950), Nelder e Wedderburn (1972),",
      "McFadden (1974), Hauck e Donner (1977), Prentice e Pyke (1979), White (1980), Dalal et al. (1989), Gelman et al. (2008)",
      "e Kline e Boyd (2010)."
    ),
    paste(
      "How to specify, estimate and interpret generalized linear models (GLMs) for binary outcomes and count data: comparison",
      "between the linear probability model (LPM with HC₁ robust standard errors), Logit and Probit, local slope βP(1 − P),",
      "the β/4 rule, odds ratios e^β, partial effects at the average (PEA) and average partial effects (APE); multiple logistic",
      "regression, Wald (z²) and likelihood-ratio (−2 log ℓ) tests, deviance G², standardized residuals, Simpson's paradox",
      "(UCBadmit), confusion matrix, ROC curve, AUC and Youden's J index; Poisson regression with exposure/offset, quasi-maximum",
      "likelihood (QMLE with scale factor σ̂), Negative Binomial (Gamma-Poisson) and zero-inflated Poisson (ZIP). The \"Going further\"",
      "menu covers the exponential family with logit, probit and complementary log-log links, prior predictive simulation,",
      "step-by-step Newton-Raphson/IRLS, complete separation, the Hauck-Donner effect and Cauchy(0, 2.5) regularization.",
      "Content follows Agresti and Finlay (Statistical Methods for the Social Sciences, chs. 8 and 15), Wooldridge (Introductory",
      "Econometrics, chs. 7, 8 and 17), Casella and Berger (Statistical Inference, chs. 3, 10 and 12), Gelman et al. (Bayesian",
      "Data Analysis, ch. 16) and McElreath (Statistical Rethinking, chs. 10–12), with bridges to Morettin and Bussab",
      "(Estatística Básica, chs. 6 and 11), Angrist and Pischke (2009), Lohr (1999), Lu and Lohr (2021), Yuksel and Aydede (n.d.),",
      "Youden (1950), Nelder and Wedderburn (1972), McFadden (1974), Hauck and Donner (1977), Prentice and Pyke (1979),",
      "White (1980), Dalal et al. (1989), Gelman et al. (2008) and Kline and Boyd (2010)."
    )
  ),
  referencias = list(
    referencia_livro("Agresti, A., & Finlay, B.", 2009, "Statistical methods for the social sciences", "Pearson Prentice Hall", edicao = 4),
    referencia_livro("Angrist, J. D., & Pischke, J.-S.", 2009, "Mostly harmless econometrics: An empiricist's companion", "Princeton University Press"),
    referencia_livro("Casella, G., & Berger, R. L.", 2002, "Statistical inference", "Duxbury", edicao = 2),
    referencia_artigo(
      "Dalal, S. R., Fowlkes, E. B., & Hoadley, B.", 1989,
      "Risk analysis of the Space Shuttle: Pre-Challenger prediction of failure",
      "Journal of the American Statistical Association", 84, "945–957", numero = 408,
      doi = "10.1080/01621459.1989.10478858"
    ),
    referencia_livro("Gelman, A., Carlin, J. B., Stern, H. S., Dunson, D. B., Vehtari, A., & Rubin, D. B.", 2013, "Bayesian data analysis", "Chapman & Hall/CRC", edicao = 3),
    referencia_artigo(
      "Gelman, A., Jakulin, A., Pittau, M. G., & Su, Y.-S.", 2008,
      "A weakly informative default prior distribution for logistic and other regression models",
      "The Annals of Applied Statistics", 2, "1360–1383", numero = 4,
      doi = "10.1214/08-AOAS191"
    ),
    referencia_artigo(
      "Hauck, W. W., Jr., & Donner, A.", 1977,
      "Wald's test as applied to hypotheses in logit analysis",
      "Journal of the American Statistical Association", 72, "851–853", numero = 360,
      doi = "10.1080/01621459.1977.10479969"
    ),
    referencia_artigo(
      "Kline, M. A., & Boyd, R.", 2010,
      "Population size predicts technological complexity in Oceania",
      "Proceedings of the Royal Society B: Biological Sciences", 277, "2559–2564", numero = 1693,
      doi = "10.1098/rspb.2010.0452"
    ),
    referencia_livro("Lohr, S. L.", 1999, "Sampling: Design and analysis", "Duxbury Press"),
    referencia_livro("Lu, Y., & Lohr, S. L.", 2021, "R companion for Sampling: Design and analysis", "CRC Press", edicao = 3),
    referencia_livro("McElreath, R.", 2020, "Statistical rethinking: A Bayesian course with examples in R and Stan", "CRC Press", edicao = 2),
    referencia_capitulo(
      "McFadden, D.", 1974,
      "Conditional logit analysis of qualitative choice behavior",
      "P. Zarembka", "Frontiers in econometrics", "105–142", "Academic Press",
      plural_ed = FALSE
    ),
    referencia_livro("Morettin, P. A., & Bussab, W. O.", 2010, "Estatística básica", "Saraiva", edicao = 6),
    referencia_artigo(
      "Nelder, J. A., & Wedderburn, R. W. M.", 1972,
      "Generalized linear models",
      "Journal of the Royal Statistical Society: Series A (General)", 135, "370–384", numero = 3,
      doi = "10.2307/2344614"
    ),
    referencia_artigo(
      "Prentice, R. L., & Pyke, R.", 1979,
      "Logistic disease incidence models and case-control studies",
      "Biometrika", 66, "403–411", numero = 3,
      doi = "10.1093/biomet/66.3.403"
    ),
    referencia_artigo(
      "White, H.", 1980,
      "A heteroskedasticity-consistent covariance matrix estimator and a direct test for heteroskedasticity",
      "Econometrica", 48, "817–838", numero = 4,
      doi = "10.2307/1912934"
    ),
    referencia_livro("Wooldridge, J. M.", 2013, "Introductory econometrics: A modern approach", "South-Western Cengage Learning", edicao = 5),
    referencia_artigo(
      "Youden, W. J.", 1950,
      "Index for rating diagnostic tests",
      "Cancer", 3, "32–35", numero = 1,
      doi = "10.1002/1097-0142(1950)3:1<32::AID-CNCR2820030106>3.0.CO;2-3"
    ),
    referencia_livro("Yuksel, M., & Aydede, Y.", tr("s.d.", "n.d."), "Causal inference and machine learning: In economics, social, and health sciences", url = "https://www.causalmlbook.com")
  ),
  bslib::nav_panel(
    tr("Binária: LPM, Logit e Probit", "Binary: LPM, Logit & Probit"),
    value = "binaria_logit",
    shiny::tags$style(".tabela-app th { text-transform: none; }"),
    mod_binaria_logit_ui("binaria_logit")
  ),
  bslib::nav_panel(
    tr("Inferência, ajuste e ROC", "Inference, fit & ROC"),
    value = "inferencia_logit",
    mod_inferencia_logit_ui("inferencia_logit")
  ),
  bslib::nav_panel(
    tr("Poisson e superdispersão", "Poisson & overdispersion"),
    value = "poisson_contagens",
    mod_poisson_contagens_ui("poisson_contagens")
  ),
  bslib::nav_menu(
    tr("Para ir além", "Going further"),
    bslib::nav_panel(
      tr("Família exponencial, IRLS e separação", "Exponential family, IRLS & separation"),
      value = "alem_glm",
      mod_alem_glm_ui("alem_glm")
    )
  )
)

server <- function(input, output, session) {
  modo <- modo_app(input)

  mod_binaria_logit_server("binaria_logit", modo)
  mod_inferencia_logit_server("inferencia_logit", modo)
  mod_poisson_contagens_server("poisson_contagens", modo)
  mod_alem_glm_server("alem_glm", modo)
}

shiny::shinyApp(ui, server)
