# =============================================================================
# Script:  app.R (tópico Qui-quadrado de aderência e independência)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-08
#
# Entrada:
#   - _app_scripts/apps/comum/utilitarios.R
#   - _app_scripts/apps/qui-quadrado/modulos/dados.R
#   - _app_scripts/apps/qui-quadrado/modulos/mod_*.R
# Saída:
#   - aplicativo Shiny (publicado no Space do Hugging Face em /qui-quadrado/
#     e, em inglês, em /en/chi-squared/)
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
  titulo = tr("Qui-quadrado de aderência e independência", "Chi-squared goodness of fit and independence"),
  versao = tr("0.3 (dezembro de 2026)", "0.3 (December 2026)"),
  descricao = tr(
    paste(
      "Como testar aderência a modelos probabilísticos e associação entre variáveis categóricas: teste qui-quadrado",
      "de aderência e razão de verossimilhanças G² (com desconto gl = k − 1 − m para parâmetros estimados),",
      "independência versus homogeneidade em tabelas de contingência (resíduos padronizados zᵢⱼ, medidas nominais",
      "C, T e V de Cramér e coeficiente ordinal γ̂ de Goodman e Kruskal), teste de Kolmogorov-Smirnov (comparando os",
      "dois lados do degrau com o gráfico Q-Q normal) e inferência para correlação linear (teste t exato para ρ = 0 e",
      "transformação ξ de Fisher para H₀: ρ = ρ₀ e intervalos de confiança). O menu \"Para ir além\" compara o",
      "qui-quadrado sem correção, a correção de Yates e o teste exato de Fisher pela distribuição hipergeométrica",
      "condicional em amostras pequenas, separando significância e razão de chances θ̂. O conteúdo segue Morettin e",
      "Bussab (Estatística Básica, caps. 4, 6, 13 e 14) e Agresti e Finlay (Statistical Methods for the Social",
      "Sciences, caps. 6, 7, 8 e 9), com Casella e Berger (Statistical Inference, caps. 4, 5, 8 e 10), Cramér (1946),",
      "Fisher (1922, 1924, 1934, 1935), Yates (1934), Chernoff e Lehmann (1954), Goodman e Kruskal (1954, 1963) e",
      "Lilliefors (1967) no aprofundamento."
    ),
    paste(
      "How to test goodness of fit to probability models and association between categorical variables: Pearson's",
      "chi-squared and likelihood-ratio G² goodness-of-fit tests (with the df = k − 1 − m reduction for estimated",
      "parameters), independence versus homogeneity in contingency tables (standardized residuals zᵢⱼ, nominal",
      "measures C, T and Cramér's V, plus Goodman and Kruskal's ordinal γ̂), Kolmogorov-Smirnov test (contrasting",
      "both sides of each ECDF jump alongside the normal Q-Q plot) and inference for linear correlation (exact t test",
      "for ρ = 0 and Fisher's ξ transform for H₀: ρ = ρ₀ and confidence intervals). The \"Going further\" menu",
      "compares uncorrected chi-squared, Yates's continuity correction and Fisher's exact test via the conditional",
      "hypergeometric distribution in small samples, separating p-values from the odds ratio θ̂. Content follows",
      "Morettin and Bussab (Estatística Básica, chs. 4, 6, 13 and 14) and Agresti and Finlay (Statistical Methods for",
      "the Social Sciences, chs. 6, 7, 8 and 9), with Casella and Berger (Statistical Inference, chs. 4, 5, 8 and 10),",
      "Cramér (1946), Fisher (1922, 1924, 1934, 1935), Yates (1934), Chernoff and Lehmann (1954), Goodman and Kruskal",
      "(1954, 1963) and Lilliefors (1967) in the advanced material."
    )
  ),
  referencias = list(
    referencia_livro("Agresti, A., & Finlay, B.", 2009, "Statistical methods for the social sciences", "Pearson Prentice Hall", edicao = 4),
    referencia_livro("Casella, G., & Berger, R. L.", 2002, "Statistical inference", "Duxbury", edicao = 2),
    referencia_artigo(
      "Chernoff, H., & Lehmann, E. L.", 1954,
      "The use of maximum likelihood estimates in χ² tests for goodness of fit",
      "Annals of Mathematical Statistics", 25, "579–586", numero = 3,
      doi = "10.1214/aoms/1177728726"
    ),
    referencia_livro("Cramér, H.", 1946, "Mathematical methods of statistics", "Princeton University Press"),
    referencia_artigo(
      "Fisher, R. A.", 1922,
      "On the interpretation of χ² from contingency tables, and the calculation of P",
      "Journal of the Royal Statistical Society", 85, "87–94", numero = 1,
      doi = "10.2307/2340521"
    ),
    referencia_artigo(
      "Fisher, R. A.", 1924,
      "The conditions under which χ² measures the discrepancy between observation and hypothesis",
      "Journal of the Royal Statistical Society", 87, "442–450", numero = 3
    ),
    referencia_livro("Fisher, R. A.", 1934, "Statistical methods for research workers", "Oliver and Boyd", edicao = 5),
    referencia_livro("Fisher, R. A.", 1935, "The design of experiments", "Oliver and Boyd"),
    referencia_artigo(
      "Goodman, L. A., & Kruskal, W. H.", 1954,
      "Measures of association for cross classifications",
      "Journal of the American Statistical Association", 49, "732–764", numero = 268,
      doi = "10.1080/01621459.1954.10501231"
    ),
    referencia_artigo(
      "Goodman, L. A., & Kruskal, W. H.", 1963,
      "Measures of association for cross classifications III: Approximate sampling theory",
      "Journal of the American Statistical Association", 58, "310–364", numero = 302,
      doi = "10.1080/01621459.1963.10500850"
    ),
    referencia_artigo(
      "Lilliefors, H. W.", 1967,
      "On the Kolmogorov-Smirnov test for normality with mean and variance unknown",
      "Journal of the American Statistical Association", 62, "399–402", numero = 318,
      doi = "10.1080/01621459.1967.10482916"
    ),
    referencia_livro("Morettin, P. A., & Bussab, W. O.", 2010, "Estatística básica", "Saraiva", edicao = 6),
    referencia_artigo(
      "Yates, F.", 1934,
      "Contingency tables involving small numbers and the χ² test",
      "Supplement to the Journal of the Royal Statistical Society", 1, "217–235", numero = 2,
      doi = "10.2307/2983604"
    )
  ),
  bslib::nav_panel(
    tr("Aderência", "Goodness of fit"),
    value = "aderencia",
    shiny::tags$style(".tabela-app th { text-transform: none; }"),
    mod_aderencia_ui("aderencia")
  ),
  bslib::nav_panel(tr("Independência e homogeneidade", "Independence and homogeneity"), value = "contingencia", mod_contingencia_ui("contingencia")),
  bslib::nav_panel(tr("K-S e correlação", "K-S and correlation"), value = "ks_corr", mod_ks_corr_ui("ks_corr")),
  bslib::nav_menu(
    tr("Para ir além", "Going further"),
    bslib::nav_panel(
      tr("Amostras pequenas (Fisher)", "Small samples (Fisher)"),
      value = "alem_qui2",
      mod_alem_qui2_ui("alem_qui2")
    )
  )
)

server <- function(input, output, session) {
  modo <- modo_app(input)
  mod_aderencia_server("aderencia", modo)
  mod_contingencia_server("contingencia", modo)
  mod_ks_corr_server("ks_corr", modo)
  mod_alem_qui2_server("alem_qui2", modo)
}

shiny::shinyApp(ui, server)
