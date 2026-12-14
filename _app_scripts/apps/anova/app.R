# =============================================================================
# Script:  app.R (tópico Análise de variância - ANOVA)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-14
#
# Entrada:
#   - _app_scripts/apps/comum/utilitarios.R
#   - _app_scripts/apps/anova/modulos/dados.R
#   - _app_scripts/apps/anova/modulos/mod_*.R
# Saída:
#   - aplicativo Shiny (publicado no Space do Hugging Face em /anova/
#     e, em inglês, em /en/anova/)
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
  titulo = tr("Análise de variância", "Analysis of variance"),
  versao = tr("0.3 (dezembro de 2026)", "0.3 (December 2026)"),
  descricao = tr(
    paste(
      "Como comparar várias médias simultaneamente pela ANOVA de um fator: decomposição das somas de quadrados",
      "(SQTotal = SQEntre + SQDentro), teste F (com equivalência F = t² para dois grupos e formulação por variáveis",
      "dummies), intervalos de confiança para médias versus intervalos de predição, diagnóstico de resíduos, teste",
      "de homocedasticidade de Bartlett ao lado das alternativas de Welch e Kruskal-Wallis, e comparações múltiplas",
      "par a par e por contrastes lineares (Tukey HSD, Bonferroni e Scheffé). O menu \"Para ir além\" faz a ponte",
      "com o modelo normal hierárquico e o agrupamento parcial (partial pooling), integrando p(τ | y) nas oito",
      "escolas do SAT-V e comparando prioris uniforme e Half-Cauchy. O conteúdo segue Morettin e Bussab (Estatística",
      "Básica, caps. 4 e 15) e Agresti e Finlay (Statistical Methods for the Social Sciences, caps. 2, 10 e 12), com",
      "Casella e Berger (Statistical Inference, cap. 11), Gelman et al. (Bayesian Data Analysis, cap. 5), Cochran",
      "(1934), Bartlett (1937), Welch (1951), Kruskal e Wallis (1952), Box (1953, 1954), Scheffé (1953), Stein (1956),",
      "Lindley (1962), Rubin (1981), Hayter (1984) e Gelman (2006) no aprofundamento."
    ),
    paste(
      "How to compare several means simultaneously via one-way ANOVA: sum-of-squares decomposition",
      "(SSTotal = SSBetween + SSWithin), F test (including the F = t² equivalence for two groups and dummy-variable",
      "regression formulation), confidence intervals for group means versus prediction intervals, residual diagnostics,",
      "Bartlett's homoscedasticity test alongside Welch's F and Kruskal-Wallis alternatives, and pairwise and",
      "linear-contrast multiple comparisons (Tukey HSD, Bonferroni and Scheffé). The \"Going further\" menu bridges",
      "to the hierarchical normal model and partial pooling, integrating p(τ | y) on the eight SAT-V schools and",
      "contrasting uniform and Half-Cauchy priors. Content follows Morettin and Bussab (Estatística Básica, chs. 4 and",
      "15) and Agresti and Finlay (Statistical Methods for the Social Sciences, chs. 2, 10 and 12), with Casella and",
      "Berger (Statistical Inference, ch. 11), Gelman et al. (Bayesian Data Analysis, ch. 5), Cochran (1934), Bartlett",
      "(1937), Welch (1951), Kruskal and Wallis (1952), Box (1953, 1954), Scheffé (1953), Stein (1956), Lindley (1962),",
      "Rubin (1981), Hayter (1984) and Gelman (2006) in the advanced material."
    )
  ),
  referencias = list(
    referencia_livro("Agresti, A., & Finlay, B.", 2009, "Statistical methods for the social sciences", "Pearson Prentice Hall", edicao = 4),
    referencia_artigo(
      "Bartlett, M. S.", 1937,
      "Properties of sufficiency and statistical tests",
      "Proceedings of the Royal Society of London. Series A, Mathematical and Physical Sciences", 160, "268–282", numero = 901,
      doi = "10.1098/rspa.1937.0109"
    ),
    referencia_artigo(
      "Box, G. E. P.", 1953,
      "Non-normality and tests on variances",
      "Biometrika", 40, "318–335", numero = "3–4",
      doi = "10.1093/biomet/40.3-4.318"
    ),
    referencia_artigo(
      "Box, G. E. P.", 1954,
      "Some theorems on quadratic forms applied in the study of analysis of variance problems, I. Effect of inequality of variance in the one-way classification",
      "The Annals of Mathematical Statistics", 25, "290–302", numero = 2,
      doi = "10.1214/aoms/1177728786"
    ),
    referencia_livro("Casella, G., & Berger, R. L.", 2002, "Statistical inference", "Duxbury", edicao = 2),
    referencia_artigo(
      "Cochran, W. G.", 1934,
      "The distribution of quadratic forms in a normal system, with applications to the analysis of covariance",
      "Mathematical Proceedings of the Cambridge Philosophical Society", 30, "178–191", numero = 2,
      doi = "10.1017/S0305004100016595"
    ),
    referencia_artigo(
      "Gelman, A.", 2006,
      "Prior distributions for variance parameters in hierarchical models (comment on article by Browne and Draper)",
      "Bayesian Analysis", 1, "515–534", numero = 3,
      doi = "10.1214/06-BA117A"
    ),
    referencia_livro("Gelman, A., Carlin, J. B., Stern, H. S., Dunson, D. B., Vehtari, A., & Rubin, D. B.", 2013, "Bayesian data analysis", "Chapman & Hall/CRC", edicao = 3),
    referencia_artigo(
      "Hayter, A. J.", 1984,
      "A proof of the conjecture that the Tukey-Kramer multiple comparisons procedure is conservative",
      "The Annals of Statistics", 12, "61–75", numero = 1,
      doi = "10.1214/aos/1176346392"
    ),
    referencia_artigo(
      "Kruskal, W. H., & Wallis, W. A.", 1952,
      "Use of ranks in one-criterion variance analysis",
      "Journal of the American Statistical Association", 47, "583–621", numero = 260,
      doi = "10.1080/01621459.1952.10483441"
    ),
    referencia_artigo(
      "Lindley, D. V.", 1962,
      "Discussion on Professor Stein's paper",
      "Journal of the Royal Statistical Society: Series B (Methodological)", 24, "285–287", numero = 2
    ),
    referencia_livro("Morettin, P. A., & Bussab, W. O.", 2010, "Estatística básica", "Saraiva", edicao = 6),
    referencia_artigo(
      "Rubin, D. B.", 1981,
      "Estimation in parallel randomized experiments",
      "Journal of Educational Statistics", 6, "377–401", numero = 4,
      doi = "10.3102/10769986006004377"
    ),
    referencia_artigo(
      "Scheffé, H.", 1953,
      "A method for judging all contrasts in the analysis of variance",
      "Biometrika", 40, "87–110", numero = "1–2",
      doi = "10.1093/biomet/40.1-2.87"
    ),
    referencia_artigo(
      "Stein, C.", 1956,
      "Inadmissibility of the usual estimator for the mean of a multivariate normal distribution",
      "Proceedings of the Third Berkeley Symposium on Mathematical Statistics and Probability", 1, "197–206"
    ),
    referencia_artigo(
      "Welch, B. L.", 1951,
      "On the comparison of several mean values: An alternative approach",
      "Biometrika", 38, "330–336", numero = "3–4",
      doi = "10.1093/biomet/38.3-4.330"
    )
  ),
  bslib::nav_panel(
    tr("Decomposição e F", "Decomposition and F"),
    value = "decomposicao",
    shiny::tags$style(".tabela-app th { text-transform: none; }"),
    mod_decomposicao_anova_ui("decomposicao")
  ),
  bslib::nav_panel(tr("Pressupostos e Bartlett", "Assumptions and Bartlett"), value = "pressupostos", mod_pressupostos_anova_ui("pressupostos")),
  bslib::nav_panel(tr("Comparações múltiplas", "Multiple comparisons"), value = "comparacoes", mod_comparacoes_anova_ui("comparacoes")),
  bslib::nav_menu(
    tr("Para ir além", "Going further"),
    bslib::nav_panel(
      tr("Agrupamento parcial (hierárquico)", "Partial pooling (hierarchical)"),
      value = "alem_anova",
      mod_alem_anova_ui("alem_anova")
    )
  )
)

server <- function(input, output, session) {
  modo <- modo_app(input)
  anova_reativa <- shiny::reactiveVal(NULL)

  mod_decomposicao_anova_server("decomposicao", modo, anova_reativa)
  mod_pressupostos_anova_server("pressupostos", modo, anova_reativa)
  mod_comparacoes_anova_server("comparacoes", modo, anova_reativa)
  mod_alem_anova_server("alem_anova", modo)
}

shiny::shinyApp(ui, server)
