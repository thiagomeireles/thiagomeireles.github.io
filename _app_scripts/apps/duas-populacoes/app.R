# =============================================================================
# Script:  app.R (tópico Comparação de duas populações)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-07
#
# Entrada:
#   - _app_scripts/apps/comum/utilitarios.R
#   - _app_scripts/apps/duas-populacoes/modulos/dados.R
#   - _app_scripts/apps/duas-populacoes/modulos/mod_*.R
# Saída:
#   - aplicativo Shiny (publicado no Space do Hugging Face em /duas-populacoes/
#     e, em inglês, em /en/two-populations/)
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
  titulo = tr("Comparação de duas populações", "Comparing two populations"),
  versao = tr("0.3 (dezembro de 2026)", "0.3 (December 2026)"),
  descricao = tr(
    paste(
      "Como comparar dois grupos na inferência estatística: amostras independentes (teste F de variâncias, t",
      "combinado sob homocedasticidade, t de Welch-Satterthwaite no problema de Behrens-Fisher, Wilcoxon/Mann-Whitney,",
      "tamanho de efeito d e probabilidade de superioridade), amostras pareadas (ganho de precisão pela correlação",
      "intrapar, eliminação de efeitos fixos individuais e Wilcoxon de postos sinalizados) e duas proporções",
      "(teste Z com proporção combinada, IC de Wald, teste exato de Fisher hipergeométrico, IC ajustado +1/+1, risco",
      "relativo e teste de McNemar para pares 2 × 2). O menu \"Para ir além\" apresenta o teste de permutação sob a",
      "nula aguda de Fisher (exato ou por Monte Carlo em médias, medianas e postos) e compara seu poder e tamanho",
      "empírico aos de t e Wilcoxon sob assimetria, contaminação por outliers e heterocedasticidade. O conteúdo segue",
      "Morettin e Bussab (Estatística Básica, caps. 4 e 13) e Agresti e Finlay (Statistical Methods for the Social",
      "Sciences, caps. 7, 8 e 12), com Casella e Berger (Statistical Inference, caps. 5, 6, 7, 8, 10 e 11), Wooldridge",
      "(Introductory Econometrics, caps. 7, 8 e 13), Lehmann (Nonparametrics, cap. 2) e Cunningham (Causal Inference:",
      "The Remix, 2ª ed. online de The Mixtape, cap. 3) no aprofundamento."
    ),
    paste(
      "How to compare two groups in statistical inference: independent samples (variance F test, pooled t under",
      "homoscedasticity, Welch-Satterthwaite t for the Behrens-Fisher problem, Wilcoxon/Mann-Whitney, Cohen's d and",
      "probability of superiority), paired samples (precision gain from within-pair correlation, removal of unit fixed",
      "effects and Wilcoxon signed-rank test) and two proportions (pooled Z test, Wald CI, hypergeometric Fisher's",
      "exact test, +1/+1 adjusted CI, relative risk and McNemar's test for 2 × 2 matched pairs). The \"Going further\"",
      "menu introduces randomization/permutation testing under Fisher's sharp null (exact enumeration or Monte Carlo",
      "across means, medians and ranks) and compares its empirical power and Type I error against t and Wilcoxon under",
      "skewness, outlier contamination and heteroscedasticity. Content follows Morettin and Bussab (Estatística Básica,",
      "chs. 4 and 13) and Agresti and Finlay (Statistical Methods for the Social Sciences, chs. 7, 8 and 12), with Casella",
      "and Berger (Statistical Inference, chs. 5, 6, 7, 8, 10 and 11), Wooldridge (Introductory Econometrics, chs. 7, 8",
      "and 13), Lehmann (Nonparametrics, ch. 2) and Cunningham (Causal Inference: The Remix, online 2nd ed. of The Mixtape,",
      "ch. 3) in the advanced material."
    )
  ),
  referencias = list(
    referencia_artigo(
      "Agresti, A., & Caffo, B.", 2000,
      "Simple and effective confidence intervals for proportions and differences of proportions result from adding two successes and two failures",
      "The American Statistician", 54, "280–288", numero = 4,
      doi = "10.1080/00031305.2000.10474560"
    ),
    referencia_livro("Agresti, A., & Finlay, B.", 2009, "Statistical methods for the social sciences", "Pearson Prentice Hall", edicao = 4),
    referencia_livro("Casella, G., & Berger, R. L.", 2002, "Statistical inference", "Duxbury", edicao = 2),
    referencia_livro("Cunningham, S.", tr("s.d.", "n.d."), "Causal inference: The remix", edicao = 2, url = "https://mixtape.scunning.com"),
    referencia_livro("Lehmann, E. L.", 1975, "Nonparametrics: Statistical methods based on ranks", "Holden-Day"),
    referencia_livro("Morettin, P. A., & Bussab, W. O.", 2010, "Estatística básica", "Saraiva", edicao = 6),
    referencia_artigo(
      "Phipson, B., & Smyth, G. K.", 2010,
      "Permutation p-values should never be zero: Calculating exact p-values when permutations are randomly drawn",
      "Statistical Applications in Genetics and Molecular Biology", 9, tr("artigo 39", "Article 39"), numero = 1,
      doi = "10.2202/1544-6115.1585"
    ),
    referencia_artigo(
      "Welch, B. L.", 1947,
      "The generalization of \"Student's\" problem when several different population variances are involved",
      "Biometrika", 34, "28–35", numero = "1–2",
      doi = "10.1093/biomet/34.1-2.28"
    ),
    referencia_livro("Wooldridge, J. M.", 2013, "Introductory econometrics: A modern approach", "Cengage Learning", edicao = 5)
  ),
  bslib::nav_panel(
    tr("Independentes", "Independent"),
    value = "indep",
    shiny::tags$style(".tabela-app th { text-transform: none; }"),
    mod_independentes_ui("indep")
  ),
  bslib::nav_panel(tr("Pareadas", "Paired"), value = "pareadas", mod_pareadas_ui("pareadas")),
  bslib::nav_panel(tr("Duas proporções", "Two proportions"), value = "prop2", mod_proporcoes_2_ui("prop2")),
  bslib::nav_menu(
    tr("Para ir além", "Going further"),
    bslib::nav_panel(
      tr("Permutação e robustez", "Permutation and robustness"),
      value = "alem_duas_pop",
      mod_alem_duas_pop_ui("alem_duas_pop")
    )
  )
)

server <- function(input, output, session) {
  modo <- modo_app(input)
  mod_independentes_server("indep", modo)
  mod_pareadas_server("pareadas", modo)
  mod_proporcoes_2_server("prop2", modo)
  mod_alem_duas_pop_server("alem_duas_pop", modo)
}

shiny::shinyApp(ui, server)
