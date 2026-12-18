# =============================================================================
# Script:  mod_lgn.R (módulo: Lei dos Grandes Números)
# Autor:  Thiago Meireles
# Atualizado: 2026-11-30
#
# Entrada:
#   - nenhuma (carregado por _app_scripts/apps/teoremas-limite/app.R)
# Saída:
#   - funções mod_lgn_ui() e mod_lgn_server()
# =============================================================================

texto_lgn <- function() {
  tr(
    shiny::withMathJax(
      shiny::p(
        "Quando um experimento é repetido sob as mesmas condições, de forma independente e com valor esperado finito",
        "\\(\\mu\\), a média acumulada \\(\\bar{X}_n = \\frac{1}{n}\\sum_{i=1}^{n} X_i\\) aproxima-se de \\(\\mu\\) à",
        "medida que \\(n\\) cresce (Morettin e Bussab, seção 11.2 e Problemas 11.33 e 11.34, que supõem variância",
        "finita; Wooldridge, apêndice C.3,",
        "eq. C.8; Casella e Berger, Teos. 5.5.2 e 5.5.9). Casella e Berger enunciam os dois teoremas com variância",
        "finita, mas observam que, para a Lei Forte, basta a média finita (Miscellanea 5.8.4).",
        "É essa propriedade, a consistência, que garante que frequências relativas e médias de uma amostra",
        "aleatória grande recuperem as probabilidades e os parâmetros da população."
      ),
      shiny::p(
        "A convergência, no entanto, ocorre por diluição e não por compensação: dez caras seguidas no início não",
        "tornam coroas mais prováveis nos lançamentos seguintes; elas apenas pesam cada vez menos no denominador",
        "\\(n\\). Já o estreitamento em torno de \\(\\mu\\) segue a escala \\(\\sigma / \\sqrt{n}\\), ilustrada",
        "pela faixa \\(\\mu \\pm 1{,}96\\,\\sigma/\\sqrt{n}\\). Por isso, reduzir a incerteza pela metade exige",
        "multiplicar o tamanho da amostra por quatro."
      ),
      shiny::p(
        shiny::strong("Experimente:"),
        "com o eixo logarítmico ativado, observe as primeiras 10 ou 20 repetições, em que as trajetórias costumam",
        "oscilar longe de \\(\\mu\\). Depois desative a escala logarítmica para ver as mesmas trajetórias na escala",
        "linear e notar quão devagar a faixa afunila depois das primeiras centenas de sorteios."
      )
    ),
    shiny::withMathJax(
      shiny::p(
        "When an experiment is repeated independently under identical conditions with finite expected value",
        "\\(\\mu\\), the running mean \\(\\bar{X}_n = \\frac{1}{n}\\sum_{i=1}^{n} X_i\\) settles toward \\(\\mu\\)",
        "as \\(n\\) grows (Morettin and Bussab, section 11.2 and Problems 11.33 and 11.34, which assume finite",
        "variance; Wooldridge, appendix C.3,",
        "eq. C.8; Casella and Berger, Thms. 5.5.2 and 5.5.9). Casella and Berger state both theorems under finite",
        "variance, but note that a finite mean is enough for the Strong Law (Miscellanea 5.8.4).",
        "This property, consistency, is what ensures that relative frequencies and means from a large random",
        "sample recover the population's probabilities and parameters."
      ),
      shiny::p(
        "Convergence, however, works by dilution, not compensation: ten heads in a row at the start do not make",
        "tails more likely in later tosses; they just carry less weight as the denominator \\(n\\) grows. The",
        "band \\(\\mu \\pm 1.96\\,\\sigma/\\sqrt{n}\\), in turn, narrows at rate \\(1/\\sqrt{n}\\), so halving the",
        "margin of error requires quadrupling the sample size."
      ),
      shiny::p(
        shiny::strong("Try it:"),
        "with the log axis on, look at the first 10 or 20 repetitions, where the paths often stray far from",
        "\\(\\mu\\). Then turn off the logarithmic scale to see the same paths on a linear axis and notice how",
        "slowly the band narrows after the first few hundred draws."
      )
    )
  )
}

cuidados_lgn <- function() {
  tr(
    c(
      "Falácia do apostador" = "a moeda não tem memória. A média converge porque novos sorteios diluem o desvio inicial, não porque resultados opostos passem a ser \"devidos\".",
      "Amostra viciada não converge para μ" = "se o mecanismo de seleção exclui parte da população, X̄ₙ converge para a média do subgrupo amostrado, perpetuando o viés.",
      "A esperança precisa ser finita" = "distribuições de cauda extrema como a Cauchy não têm valor esperado; a aba \"Para ir além\" mostra a média acumulada saltando sem nunca se estabilizar."
    ),
    c(
      "Gambler's fallacy" = "the coin has no memory. The mean converges because new draws dilute the early deviation, not because opposite outcomes become \"due\".",
      "A biased sample does not converge to μ" = "if the selection mechanism leaves out part of the population, X̄ₙ converges to the mean of the sampled subgroup, and the bias persists.",
      "The expectation must be finite" = "heavy-tailed distributions such as the Cauchy have no expected value; the \"Going further\" tab shows the running mean jumping without ever settling."
    )
  )
}

mod_lgn_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 300,
      shiny::selectInput(
        ns("experimento"), tr("Experimento", "Experiment"),
        choices = stats::setNames(names(experimentos_lgn), purrr::map_chr(experimentos_lgn, "rotulo"))
      ),
      shiny::sliderInput(ns("n_max"), tr("Número de repetições", "Number of repetitions"), min = 100, max = 10000, value = 2000, step = 100, sep = sep_milhar()),
      shiny::sliderInput(ns("trajetorias"), tr("Número de trajetórias", "Number of paths"), min = 1, max = 20, value = 5, step = 1),
      shiny::checkboxInput(ns("escala_log"), tr("Eixo x em escala logarítmica", "Logarithmic x axis"), value = TRUE),
      shiny::checkboxInput(ns("faixa"), tr("Mostrar faixa pontual de 95%", "Show pointwise 95% band"), value = TRUE),
      shiny::actionButton(ns("sortear"), tr("Sortear novamente", "Draw again"), class = "btn-primary", icon = shiny::icon("dice"))
    ),
    bslib::layout_columns(
      fill = FALSE,
      bslib::value_box(
        title = tr("Valor esperado (μ)", "Expected value (μ)"),
        value = shiny::textOutput(ns("mu")),
        theme = "primary"
      ),
      bslib::value_box(
        title = tr("Médias ao final das trajetórias", "Means at the end of the paths"),
        value = shiny::textOutput(ns("finais")),
        shiny::textOutput(ns("finais_desc")),
        theme = "info"
      )
    ),
    bslib::card(
      full_screen = TRUE,
      bslib::card_body(shiny::plotOutput(ns("grafico"), height = "440px"))
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(texto_lgn())
      ),
      cartao_cuidados(tr("Cuidados", "Watch out"), cuidados_lgn())
    )
  )
}

mod_lgn_server <- function(id, modo = shiny::reactive("light")) {
  shiny::moduleServer(id, function(input, output, session) {

    # Sorteia uma vez no máximo dos sliders; mudar n ou o número de trajetórias só recorta,
    # de modo que as mesmas trajetórias se estendem ou encolhem em vez de serem trocadas.
    base <- shiny::reactive({
      input$sortear
      shiny::req(input$experimento)
      experimento <- experimentos_lgn[[input$experimento]]
      list(experimento = experimento, medias_lista = gerar_medias_acumuladas(experimento, 10000L, 20L))
    })

    n_max_d <- shiny::debounce(shiny::reactive(input$n_max), 250)
    n_traj_d <- shiny::debounce(shiny::reactive(input$trajetorias), 250)

    sorteios <- shiny::reactive({
      shiny::req(is.finite(n_max_d()), is.finite(n_traj_d()))
      b <- base()
      n_max <- as.integer(n_max_d())
      n_traj <- as.integer(n_traj_d())
      list(
        experimento = b$experimento,
        n_max = n_max,
        medias_lista = purrr::map(b$medias_lista[seq_len(n_traj)], \(m) m[seq_len(n_max)])
      )
    })

    medias_finais <- shiny::reactive({
      s <- sorteios()
      purrr::map_dbl(s$medias_lista, \(m) m[s$n_max])
    })

    output$mu <- shiny::renderText(fmt_num(sorteios()$experimento$media, 3))

    output$finais <- shiny::renderText({
      f <- medias_finais()
      if (length(f) == 1L) return(fmt_num(f, 3))
      sprintf(tr("%s a %s", "%s to %s"), fmt_num(min(f), 3), fmt_num(max(f), 3))
    })

    output$finais_desc <- shiny::renderText({
      s <- sorteios()
      desvio <- max(abs(medias_finais() - s$experimento$media))
      sprintf(
        tr("Maior distância de μ após %s repetições: %s", "Largest distance from μ after %s repetitions: %s"),
        fmt_num(s$n_max, 0), fmt_num(desvio, 3)
      )
    })

    output$grafico <- shiny::renderPlot({
      s <- sorteios()
      pontos <- pontos_grafico(s$n_max, isTRUE(input$escala_log))
      trajetorias <- extrair_trajetorias(s$medias_lista, pontos)
      mu <- s$experimento$media
      pal <- paleta_modo(modo())
      faixa <- data.frame(
        n   = pontos,
        inf = mu - 1.96 * s$experimento$dp / sqrt(pontos),
        sup = mu + 1.96 * s$experimento$dp / sqrt(pontos)
      )
      rotulos <- rotulos_eixo()

      grafico <- ggplot2::ggplot()

      if (isTRUE(input$faixa)) {
        grafico <- grafico +
          ggplot2::geom_ribbon(data = faixa, ggplot2::aes(x = n, ymin = inf, ymax = sup), fill = paleta_modo(modo())$destaque, alpha = 0.18)
      }

      grafico <- grafico +
        ggplot2::geom_hline(yintercept = mu, linetype = "dashed", linewidth = 0.9, colour = pal$linha) +
        ggplot2::geom_line(
          data = trajetorias,
          ggplot2::aes(x = n, y = media, group = trajetoria, colour = trajetoria),
          linewidth = 0.7, alpha = 0.85
        ) +
        ggplot2::scale_colour_viridis_d(option = "mako", begin = pal$trajetorias[1], end = pal$trajetorias[2]) +
        ggplot2::scale_y_continuous(labels = rotulos) +
        ggplot2::labs(
          title    = tr("Média acumulada conforme as repetições aumentam", "Running mean as repetitions increase"),
          subtitle = s$experimento$rotulo,
          x = tr("Número de repetições (n)", "Number of repetitions (n)"), y = tr("Média acumulada", "Running mean"),
          caption  = if (isTRUE(input$faixa)) {
            tr("Tracejado: valor esperado μ | Faixa: μ ± 1,96 σ/√n", "Dashed: expected value μ | Band: μ ± 1.96 σ/√n")
          } else {
            tr("Tracejado: valor esperado μ", "Dashed: expected value μ")
          }
        ) +
        tema_grafico(modo())

      if (isTRUE(input$escala_log)) {
        grafico + ggplot2::scale_x_log10(labels = rotulos)
      } else {
        grafico + ggplot2::scale_x_continuous(labels = rotulos)
      }
    }, alt = shiny::reactive(tr(
      "Trajetórias da média acumulada aproximando-se do valor esperado μ à medida que n cresce",
      "Running-mean paths approaching the expected value μ as n grows"
    )))
  })
}
