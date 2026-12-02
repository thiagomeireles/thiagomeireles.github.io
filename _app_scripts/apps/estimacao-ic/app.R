# =============================================================================
# Script:  app.R (tópico Estimação e intervalos de confiança)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-02
#
# Entrada:
#   - _app_scripts/apps/comum/utilitarios.R
#   - _app_scripts/apps/estimacao-ic/modulos/dados.R
#   - _app_scripts/apps/estimacao-ic/modulos/mod_*.R
# Saída:
#   - aplicativo Shiny (publicado no Space do Hugging Face em /estimacao-ic/
#     e, em inglês, em /en/estimation-ci/)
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
  titulo = tr("Estimação e intervalos de confiança", "Estimation and confidence intervals"),
  versao = tr("0.3 (dezembro de 2026)", "0.3 (December 2026)"),
  descricao = tr(
    paste(
      "Como avaliar estimadores pontuais e construir estimadores intervalares: viés, variância, erro quadrático",
      "médio (EQM) e eficiência relativa em diferentes populações; cobertura frequentista de 100 intervalos",
      "simultâneos para a média (t com S, Z com σ conhecido e Z aproximado com S); e probabilidade de cobertura",
      "exata para uma proporção comparando Wald, escore de Wilson, Agresti-Coull e Clopper-Pearson. O menu",
      "\"Para ir além\" aproxima a máxima verossimilhança (MLE) da inferência bayesiana conjugada Beta-Binomial",
      "(média e mediana a posteriori, intervalo central e região HPD). O conteúdo segue Morettin e Bussab",
      "(Estatística Básica, cap. 11 e seção 12.10) e Agresti e Finlay (Statistical Methods for the Social Sciences,",
      "cap. 5), com Casella e Berger (Statistical Inference, caps. 7, 9 e 10), Gelman et al. (Bayesian Data",
      "Analysis, cap. 2), Wilson (1927), Clopper e Pearson (1934) e Agresti e Coull (1998) no aprofundamento."
    ),
    paste(
      "How to evaluate point estimators and construct interval estimators: bias, variance, mean squared error",
      "(MSE) and relative efficiency across parent populations; frequentist coverage of 100 simultaneous",
      "intervals for the mean (Student's t with S, normal Z with known σ and approximate Z with S); and exact",
      "coverage probability for a proportion comparing Wald, Wilson score, Agresti-Coull and Clopper-Pearson",
      "intervals. The \"Going further\" menu connects maximum likelihood (MLE) to conjugate Beta-Binomial",
      "Bayesian inference (posterior mean and median, central interval and HPD region). Content follows Morettin",
      "and Bussab (Estatística Básica, ch. 11 and section 12.10) and Agresti and Finlay (Statistical Methods for",
      "the Social Sciences, ch. 5), with Casella and Berger (Statistical Inference, chs. 7, 9 and 10), Gelman",
      "et al. (Bayesian Data Analysis, ch. 2), Wilson (1927), Clopper and Pearson (1934) and Agresti and Coull",
      "(1998) in the advanced material."
    )
  ),
  referencias = list(
    referencia_artigo(
      "Agresti, A., & Coull, B. A.", 1998,
      "Approximate is better than \"exact\" for interval estimation of binomial proportions",
      "The American Statistician", 52, "119–126", numero = 2, doi = "10.1080/00031305.1998.10480550"
    ),
    referencia_livro("Agresti, A., & Finlay, B.", 2009, "Statistical methods for the social sciences", "Pearson Prentice Hall", edicao = 4),
    referencia_livro("Casella, G., & Berger, R. L.", 2002, "Statistical inference", "Duxbury", edicao = 2),
    referencia_artigo(
      "Clopper, C. J., & Pearson, E. S.", 1934,
      "The use of confidence or fiducial limits illustrated in the case of the binomial",
      "Biometrika", 26, "404–413", numero = 4, doi = "10.1093/biomet/26.4.404"
    ),
    referencia_livro("Gelman, A., Carlin, J. B., Stern, H. S., Dunson, D. B., Vehtari, A., & Rubin, D. B.", 2013, "Bayesian data analysis", "Chapman & Hall/CRC", edicao = 3),
    referencia_livro("Morettin, P. A., & Bussab, W. O.", 2010, "Estatística básica", "Saraiva", edicao = 6),
    referencia_artigo(
      "Wilson, E. B.", 1927,
      "Probable inference, the law of succession, and statistical inference",
      "Journal of the American Statistical Association", 22, "209–212", numero = 158, doi = "10.1080/01621459.1927.10502953"
    )
  ),
  bslib::nav_panel(
    tr("Propriedades", "Properties"),
    value = "propriedades",
    shiny::tags$style(".tabela-app th { text-transform: none; }"),
    mod_propriedades_ui("propriedades")
  ),
  bslib::nav_panel(tr("IC para média", "CI for mean"), value = "ic_media", mod_ic_media_ui("ic_media")),
  bslib::nav_panel(tr("IC para proporção", "CI for proportion"), value = "ic_prop", mod_ic_prop_ui("ic_prop")),
  bslib::nav_menu(
    tr("Para ir além", "Going further"),
    bslib::nav_panel(
      tr("MLE e intervalo credível bayesiano", "MLE and Bayesian credible interval"),
      value = "alem_estimacao",
      mod_alem_estimacao_ui("alem_estimacao")
    )
  )
)

server <- function(input, output, session) {
  modo <- modo_app(input)
  mod_propriedades_server("propriedades", modo)
  mod_ic_media_server("ic_media", modo)
  mod_ic_prop_server("ic_prop", modo)
  mod_alem_estimacao_server("alem_estimacao", modo)
}

shiny::shinyApp(ui, server)
