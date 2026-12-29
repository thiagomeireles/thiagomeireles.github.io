# =============================================================================
# Script:  app.R (tópico Modelos ordinais, multinomiais, Tobit e seleção)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-29 (v0.3)
#
# Entrada:
#   - _app_scripts/apps/comum/utilitarios.R
#   - _app_scripts/apps/ordinais-selecao/modulos/dados.R
#   - _app_scripts/apps/ordinais-selecao/modulos/mod_*.R
# Saída:
#   - aplicativo Shiny (Space do Hugging Face; telas cheias em apps/ordinais-selecao/ e apps/en/ordinal-selection/)
# =============================================================================

options(scipen = 999)

pasta_comum <- if (dir.exists("comum")) "comum" else file.path("..", "comum")

modulos <- sort(list.files("modulos", pattern = "\\.R$", full.names = TRUE))
modulos <- c(modulos[basename(modulos) == "dados.R"], modulos[basename(modulos) != "dados.R"])

c(list.files(pasta_comum, pattern = "\\.R$", full.names = TRUE), modulos) |>
  purrr::walk(source)

ui <- pagina_tema(
  titulo = tr(
    "Modelos ordinais, multinomiais, Tobit e seleção",
    "Ordinal, multinomial, Tobit and selection models"
  ),
  versao = tr("0.3 (dezembro de 2026)", "0.3 (December 2026)"),
  descricao = tr(
    paste(
      "Extensões da regressão linear e dos GLMs para respostas categóricas com três ou mais níveis, soluções de canto,",
      "censura, truncamento e seleção amostral. O aplicativo compara MQO nos códigos numéricos com o logit acumulado de",
      "chances proporcionais nos dados de ideologia política por partido (Agresti e Finlay, seções 8.5 e 15.4; McCullagh,",
      "1980; McElreath, seção 12.3), testa a proporcionalidade contra o logit acumulado irrestrito e contrasta escores",
      "lineares com incrementos monotônicos em simplex para preditores ordinais (McElreath, seção 12.4; Bürkner e",
      "Charpentier, 2020); ilustra o logit multinomial (softmax) com atributos do indivíduo e da alternativa, invariância",
      "à categoria de referência e equivalência exata com o modelo log-linear de Poisson nos dados de crença em vida após",
      "a morte (Agresti e Finlay, seções 15.5–15.7; McFadden, 1974; Gelman et al., seções 16.2 e 16.6–16.7; McElreath,",
      "seção 11.3); distingue solução de canto (Tobin, 1958; Wooldridge, seção 17.2), modelos em duas partes (Cragg, 1971),",
      "efeitos parciais médios versus comparações restritas aos positivos (Angrist e Pischke, seção 3.4.2), censura à",
      "direita (Wooldridge, seção 17.4; McElreath, seção 11.4) e truncamento (Hausman e Wise, 1977); e, em \"Para ir além\",",
      "demonstra o truncamento incidental e a correção Heckit em dois estágios com razão inversa de Mills e erros-padrão",
      "assintóticos corrigidos (Heckman, 1976, 1979; Wooldridge, seção 17.5), apoiados pela teoria de máxima",
      "verossimilhança, informação observada, Método Delta e testes da razão de verossimilhanças de Morettin e Bussab",
      "(seção 11.5) e Casella e Berger (cap. 10)."
    ),
    paste(
      "Extensions of linear regression and GLMs for categorical outcomes with three or more levels, corner solutions,",
      "censoring, truncation and sample selection. The app compares OLS on numeric codes with proportional-odds cumulative",
      "logit on the political ideology by party data (Agresti and Finlay, secs. 8.5 and 15.4; McCullagh, 1980; McElreath,",
      "sec. 12.3), tests proportionality against the unrestricted cumulative logit and contrasts linear scores with",
      "monotonic simplex increments for ordinal predictors (McElreath, sec. 12.4; Bürkner and Charpentier, 2020);",
      "illustrates multinomial (softmax) logit with individual- and alternative-specific attributes, invariance to the",
      "reference category and exact equivalence with the Poisson loglinear model on the belief-in-afterlife data (Agresti",
      "and Finlay, secs. 15.5–15.7; McFadden, 1974; Gelman et al., secs. 16.2 and 16.6–16.7; McElreath, sec. 11.3);",
      "distinguishes corner solutions (Tobin, 1958; Wooldridge, sec. 17.2), two-part hurdle models (Cragg, 1971), average",
      "partial effects versus conditional-on-positive comparisons (Angrist and Pischke, sec. 3.4.2), right censoring",
      "(Wooldridge, sec. 17.4; McElreath, sec. 11.4) and truncation (Hausman and Wise, 1977); and, under \"Going further\",",
      "demonstrates incidental truncation and two-step Heckit correction with the inverse Mills ratio and corrected",
      "asymptotic standard errors (Heckman, 1976, 1979; Wooldridge, sec. 17.5), grounded in maximum likelihood, observed",
      "information, Delta Method and likelihood-ratio theory from Morettin and Bussab (sec. 11.5) and Casella and Berger",
      "(ch. 10)."
    )
  ),
  referencias = list(
    referencia_livro("Agresti, A., & Finlay, B.", 2009, "Statistical methods for the social sciences", "Pearson Prentice Hall", edicao = 4),
    referencia_livro("Angrist, J. D., & Pischke, J.-S.", 2009, "Mostly harmless econometrics: An empiricist's companion", "Princeton University Press"),
    referencia_artigo(
      "Bürkner, P.-C., & Charpentier, E.", 2020,
      "Modelling monotonic effects of ordinal predictors in Bayesian regression models",
      "British Journal of Mathematical and Statistical Psychology", 73, "420–451", numero = 3,
      doi = "10.1111/bmsp.12195"
    ),
    referencia_livro("Casella, G., & Berger, R. L.", 2002, "Statistical inference", "Duxbury", edicao = 2),
    referencia_artigo(
      "Cragg, J. G.", 1971,
      "Some statistical models for limited dependent variables with application to the demand for durable goods",
      "Econometrica", 39, "829–844", numero = 5,
      doi = "10.2307/1909582"
    ),
    referencia_livro("Gelman, A., Carlin, J. B., Stern, H. S., Dunson, D. B., Vehtari, A., & Rubin, D. B.", 2013, "Bayesian data analysis", "Chapman & Hall/CRC", edicao = 3),
    referencia_artigo(
      "Hausman, J. A., & Wise, D. A.", 1977,
      "Social experimentation, truncated distributions, and efficient estimation",
      "Econometrica", 45, "919–938", numero = 4,
      doi = "10.2307/1912682"
    ),
    referencia_artigo(
      "Heckman, J. J.", 1976,
      "The common structure of statistical models of truncation, sample selection and limited dependent variables and a simple estimator for such models",
      "Annals of Economic and Social Measurement", 5, "475–492", numero = 4
    ),
    referencia_artigo(
      "Heckman, J. J.", 1979,
      "Sample selection bias as a specification error",
      "Econometrica", 47, "153–161", numero = 1,
      doi = "10.2307/1912352"
    ),
    referencia_artigo(
      "McCullagh, P.", 1980,
      "Regression models for ordinal data",
      "Journal of the Royal Statistical Society: Series B (Methodological)", 42, "109–142", numero = 2,
      doi = "10.1111/j.2517-6161.1980.tb01109.x"
    ),
    referencia_livro("McElreath, R.", 2020, "Statistical rethinking: A Bayesian course with examples in R and Stan", "CRC Press", edicao = 2),
    referencia_capitulo(
      "McFadden, D.", 1974,
      "Conditional logit analysis of qualitative choice behavior",
      "P. Zarembka", "Frontiers in econometrics", "105–142", "Academic Press",
      plural_ed = FALSE
    ),
    referencia_livro("Morettin, P. A., & Bussab, W. O.", 2010, "Estatística básica", "Saraiva", edicao = 6),
    referencia_artigo(
      "Tobin, J.", 1958,
      "Estimation of relationships for limited dependent variables",
      "Econometrica", 26, "24–36", numero = 1,
      doi = "10.2307/1907382"
    ),
    referencia_livro("Wooldridge, J. M.", 2013, "Introductory econometrics: A modern approach", "South-Western Cengage Learning", edicao = 5)
  ),
  bslib::nav_panel(
    tr("Ordinais (logit acumulado)", "Ordinal (cumulative logit)"),
    value = "ordinal",
    shiny::tags$style(".tabela-app th { text-transform: none; }"),
    mod_ordinal_ui("ordinal")
  ),
  bslib::nav_panel(
    tr("Multinomial (softmax)", "Multinomial (softmax)"),
    value = "multinomial",
    mod_multinomial_ui("multinomial")
  ),
  bslib::nav_panel(
    tr("Tobit, censura e truncamento", "Tobit, censoring & truncation"),
    value = "tobit_censura",
    mod_tobit_censura_ui("tobit_censura")
  ),
  bslib::nav_menu(
    tr("Para ir além", "Going further"),
    bslib::nav_panel(
      tr("Seleção amostral e Heckit", "Sample selection & Heckit"),
      value = "heckit_alem",
      mod_heckit_alem_ui("heckit_alem")
    )
  )
)

server <- function(input, output, session) {
  modo <- modo_app(input)

  mod_ordinal_server("ordinal", modo)
  mod_multinomial_server("multinomial", modo)
  mod_tobit_censura_server("tobit_censura", modo)
  mod_heckit_alem_server("heckit_alem", modo)
}

shiny::shinyApp(ui, server)
