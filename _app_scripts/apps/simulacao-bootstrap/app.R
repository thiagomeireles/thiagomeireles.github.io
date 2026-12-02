# =============================================================================
# Script:  app.R (tópico Simulação e bootstrap)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-02
#
# Entrada:
#   - _app_scripts/apps/comum/utilitarios.R
#   - _app_scripts/apps/simulacao-bootstrap/modulos/*.R
# Saída:
#   - aplicativo Shiny (publicado no Space do Hugging Face em
#     /simulacao-bootstrap/ e, em inglês, em /en/simulation-bootstrap/)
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
  titulo = tr("Simulação e bootstrap", "Simulation and bootstrap"),
  versao = tr("0.3 (dezembro de 2026)", "0.3 (December 2026)"),
  descricao = tr(
    shiny::tagList(
      "Como gerar variáveis aleatórias no computador, aproximar probabilidades e momentos por Monte Carlo e estimar ",
      "erros padrão e intervalos de confiança por reamostragem ", shiny::em("bootstrap"), " quando não há fórmula ",
      "fechada. As três abas principais tratam do gerador congruencial linear e do método da transformação inversa, ",
      "da transformação de Box-Müller com o erro padrão de Monte Carlo na escala 1/√M e do ", shiny::em("bootstrap"),
      " não paramétrico em amostras reais e simuladas. O menu \"Para ir além\" compara o ", shiny::em("bootstrap"),
      " ao Método Delta em funções não monótonas, contrasta o ", shiny::em("bootstrap"), " paramétrico com o não ",
      "paramétrico na variância amostral e examina a falha na fronteira de U(0, θ). O conteúdo segue Morettin e ",
      "Bussab (Estatística Básica, caps. 2, 5, 7, 9, 10 e 11) e Agresti e Finlay (Statistical Methods for the Social ",
      "Sciences, cap. 5), com Casella e Berger (Statistical Inference, caps. 1, 2, 3, 5, 7 e 10), Box e Muller (1958), ",
      "Marsaglia (1968), Efron (1979) e Efron e Tibshirani (1993)."
    ),
    paste(
      "How to generate random variables on a computer, approximate probabilities and moments by Monte Carlo and",
      "estimate standard errors and confidence intervals by bootstrap resampling when closed-form expressions are",
      "unavailable. The three main tabs cover linear congruential generators and the inverse transform method,",
      "the Box-Muller transform alongside Monte Carlo standard error at the 1/√M rate and nonparametric bootstrap",
      "on real and simulated samples. The \"Going further\" menu compares the bootstrap against the Delta Method",
      "for non-monotone functions, contrasts parametric and nonparametric bootstrap for the sample variance and",
      "examines boundary failure under U(0, θ). Content follows Morettin and Bussab (Estatística Básica, chs. 2, 5,",
      "7, 9, 10 and 11) and Agresti and Finlay (Statistical Methods for the Social Sciences, ch. 5), with Casella",
      "and Berger (Statistical Inference, chs. 1, 2, 3, 5, 7 and 10), Box and Muller (1958), Marsaglia (1968),",
      "Efron (1979) and Efron and Tibshirani (1993)."
    )
  ),
  referencias = list(
    referencia_livro("Agresti, A., & Finlay, B.", 2009, "Statistical methods for the social sciences", "Pearson Prentice Hall", edicao = 4),
    referencia_artigo("Box, G. E. P., & Muller, M. E.", 1958, "A note on the generation of random normal deviates", "The Annals of Mathematical Statistics", 29, "610–611", numero = 2, doi = "10.1214/aoms/1177706645"),
    referencia_livro("Casella, G., & Berger, R. L.", 2002, "Statistical inference", "Duxbury", edicao = 2),
    referencia_artigo("Efron, B.", 1979, "Bootstrap methods: Another look at the jackknife", "The Annals of Statistics", 7, "1–26", numero = 1, doi = "10.1214/aos/1176344552"),
    referencia_livro("Efron, B., & Tibshirani, R. J.", 1993, "An introduction to the bootstrap", "Chapman & Hall"),
    referencia_artigo("Marsaglia, G.", 1968, "Random numbers fall mainly in the planes", "Proceedings of the National Academy of Sciences", 61, "25–28", numero = 1, doi = "10.1073/pnas.61.1.25"),
    referencia_livro("Morettin, P. A., & Bussab, W. O.", 2010, "Estatística básica", "Saraiva", edicao = 6)
  ),
  bslib::nav_panel(
    tr("Pseudoaleatórios e inversa", "Pseudorandom and inverse"),
    value = "prng_inversa",
    shiny::tags$style(".tabela-app th { text-transform: none; }"),
    mod_prng_inversa_ui("prng_inversa")
  ),
  bslib::nav_panel(
    tr("Box-Müller e Monte Carlo", "Box-Muller and Monte Carlo"),
    value = "box_muller_mc",
    mod_box_muller_mc_ui("box_muller_mc")
  ),
  bslib::nav_panel(
    tr("Bootstrap não paramétrico", "Nonparametric bootstrap"),
    value = "bootstrap",
    mod_bootstrap_ui("bootstrap")
  ),
  bslib::nav_menu(
    tr("Para ir além", "Going further"),
    bslib::nav_panel(
      tr("Delta, paramétrico e fronteira", "Delta, parametric and boundary"),
      value = "alem_bootstrap",
      mod_alem_bootstrap_ui("alem_bootstrap")
    )
  )
)

server <- function(input, output, session) {
  modo <- modo_app(input)
  mod_prng_inversa_server("prng_inversa", modo)
  mod_box_muller_mc_server("box_muller_mc", modo)
  mod_bootstrap_server("bootstrap", modo)
  mod_alem_bootstrap_server("alem_bootstrap", modo)
}

shiny::shinyApp(ui, server)
