# =============================================================================
# Script:  mod_tcl.R (módulo: Teorema Central do Limite)
# Autor:  Thiago Meireles
# Atualizado: 2026-11-30
#
# Entrada:
#   - nenhuma (carregado por _app_scripts/apps/teoremas-limite/app.R)
# Saída:
#   - funções mod_tcl_ui() e mod_tcl_server()
# =============================================================================

texto_tcl <- function() {
  tr(
    shiny::withMathJax(
      shiny::p(
        "Enquanto a Lei dos Grandes Números garante que \\(\\bar{X}_n\\) se aproxima de \\(\\mu\\), o Teorema Central",
        "do Limite (Morettin e Bussab, seção 10.8, Teorema 10.2 e Corolário 10.1; Casella e Berger, Teo. 5.5.15) descreve a distribuição",
        "das flutuações de \\(\\bar{X}_n\\) ao longo dessa aproximação. Para observações independentes e identicamente distribuídas com",
        "variância finita \\(0 < \\sigma^2 < \\infty\\), a média padronizada",
        "\\(Z_n = \\frac{\\bar{X}_n - \\mu}{\\sigma / \\sqrt{n}}\\) converge em distribuição para \\(N(0, 1)\\).",
        "Em termos práticos, \\(\\bar{X}_n\\) comporta-se aproximadamente como \\(N(\\mu, \\sigma^2/n)\\), em que",
        "\\(\\sigma/\\sqrt{n}\\) é o desvio padrão da média amostral (Morettin e Bussab, Teorema 10.1), estimado",
        "pelo erro padrão \\(S/\\sqrt{n}\\) (Wooldridge, apêndice C, eqs. C.6, C.12 e C.13)."
      ),
      shiny::p(
        "O resultado não exige que a população seja normal. Ela pode ser uniforme, bimodal ou assimétrica à",
        "direita e, ainda assim, o histograma das médias amostrais ganha forma de sino quando \\(n\\) cresce. A",
        "velocidade dessa aproximação, no entanto, depende da simetria e do peso das caudas da população: uma",
        "população simétrica como a uniforme já fica próxima da normal com \\(n = 5\\), ao passo que a log-normal",
        "ainda exibe cauda direita perceptível em amostras moderadas. Morettin e Bussab (seção 10.8) consideram a",
        "aproximação boa, em geral, para amostras da ordem de 30 a 50 elementos."
      ),
      shiny::p(
        shiny::strong("Experimente:"),
        "selecione a população log-normal com \\(n = 2\\) e aumente \\(n\\) aos poucos até 80. O histograma da",
        "direita perde a assimetria e se aproxima da curva normal, enquanto a população da esquerda continua",
        "a mesma."
      )
    ),
    shiny::withMathJax(
      shiny::p(
        "Whereas the Law of Large Numbers says \\(\\bar{X}_n\\) settles at \\(\\mu\\), the Central Limit Theorem",
        "(Morettin and Bussab, section 10.8, Theorem 10.2 and Corollary 10.1; Casella and Berger, Thm. 5.5.15) describes the distribution of its",
        "fluctuations along the way. For i.i.d. observations with finite variance \\(0 < \\sigma^2 < \\infty\\), the",
        "standardized mean \\(Z_n = \\frac{\\bar{X}_n - \\mu}{\\sigma / \\sqrt{n}}\\) converges in distribution to",
        "\\(N(0, 1)\\). Equivalently, \\(\\bar{X}_n\\) is approximately \\(N(\\mu, \\sigma^2/n)\\), where",
        "\\(\\sigma/\\sqrt{n}\\) is the standard deviation of the sample mean (Morettin and Bussab, Theorem 10.1),",
        "estimated by the standard error \\(S/\\sqrt{n}\\) (Wooldridge, appendix C, eqs. C.6, C.12, and C.13)."
      ),
      shiny::p(
        "The result does not require a normal population. The population can be uniform, bimodal, or right-skewed,",
        "and the histogram of the sample means still becomes bell-shaped as \\(n\\) grows. How fast this happens,",
        "however, depends on the symmetry and tail weight of the population: a symmetric population such as the",
        "uniform is already close to normal at \\(n = 5\\), whereas the log-normal still shows a noticeable right",
        "tail at moderate sample sizes. Morettin and Bussab (section 10.8) consider the approximation generally",
        "good for samples of around 30 to 50."
      ),
      shiny::p(
        shiny::strong("Try it:"),
        "pick the log-normal population with \\(n = 2\\) and raise \\(n\\) gradually up to 80. The histogram on the",
        "right loses its skewness and moves toward the normal curve, while the population on the left stays the same."
      )
    )
  )
}

cuidados_tcl <- function() {
  tr(
    c(
      "A amostra individual não vira normal" = "aumentar n aproxima da normal a distribuição da média X̄ₙ entre amostras, não o histograma dos dados brutos de uma única amostra (que converge para a própria população).",
      "A regra prática n ≥ 30" = "não é universal. Em distribuições simétricas, n = 10 já funciona bem; em rendas ou gastos muito concentrados, a média pode manter assimetria relevante mesmo com n = 30.",
      "Amostragem sem reposição" = "numa população finita de tamanho N, a variância de X̄ é multiplicada pelo fator de correção (N − n)/(N − 1), e o desvio padrão, pela raiz desse fator. O fator fica perto de 1 quando n é muito menor que N (Morettin e Bussab, cap. 10, Problema 36).",
      "Com n = 1 o TCL ainda não age" = "o histograma das médias reproduz a própria população, e a curva normal não se ajusta a ele. É o ponto de partida para ver a forma mudar."
    ),
    c(
      "A single sample does not become normal" = "increasing n brings the distribution of the mean X̄ₙ across samples closer to the normal, not the histogram of the raw data in one sample (which converges to the population itself).",
      "The n ≥ 30 rule of thumb" = "is not universal. For symmetric distributions, n = 10 already works well; for highly concentrated income or spending data, the mean can keep relevant skewness even at n = 30.",
      "Sampling without replacement" = "from a finite population of size N, the variance of X̄ is multiplied by the finite-population correction (N − n)/(N − 1), and its standard deviation by the square root of that factor. The factor is close to 1 when n is much smaller than N (Morettin and Bussab, ch. 10, Problem 36).",
      "At n = 1 the CLT has not kicked in" = "the histogram of the means is just the population, and the normal curve does not fit it. It is the starting point for watching the shape change."
    )
  )
}

mod_tcl_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 300,
      shiny::selectInput(
        ns("populacao"), tr("População", "Population"),
        choices = stats::setNames(names(populacoes_tcl), purrr::map_chr(populacoes_tcl, "rotulo"))
      ),
      shiny::sliderInput(ns("n"), tr("Tamanho de cada amostra (n)", "Size of each sample (n)"), min = 1, max = 100, value = 5, step = 1),
      shiny::sliderInput(ns("k"), tr("Número de amostras", "Number of samples"), min = 100, max = 5000, value = 1000, step = 100, sep = sep_milhar()),
      shiny::actionButton(ns("sortear"), tr("Sortear novamente", "Draw again"), class = "btn-primary", icon = shiny::icon("dice"))
    ),
    bslib::layout_columns(
      fill = FALSE,
      bslib::value_box(
        title = tr("Média das médias amostrais", "Mean of the sample means"),
        value = shiny::textOutput(ns("media")),
        shiny::textOutput(ns("media_desc")),
        theme = "primary"
      ),
      bslib::value_box(
        title = tr("Desvio padrão das médias amostrais", "Standard deviation of the sample means"),
        value = shiny::textOutput(ns("ep")),
        shiny::textOutput(ns("ep_desc")),
        theme = "info"
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(5, 7)),
      bslib::card(full_screen = TRUE, bslib::card_body(shiny::plotOutput(ns("grafico_pop"), height = "380px"))),
      bslib::card(full_screen = TRUE, bslib::card_body(shiny::plotOutput(ns("grafico_medias"), height = "380px")))
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(texto_tcl())
      ),
      cartao_cuidados(tr("Cuidados", "Watch out"), cuidados_tcl())
    )
  )
}

mod_tcl_server <- function(id, modo = shiny::reactive("light")) {
  shiny::moduleServer(id, function(input, output, session) {

    pop_amostra <- shiny::reactive({
      input$sortear
      shiny::req(input$populacao)
      pop <- populacoes_tcl[[input$populacao]]
      list(pop = pop, valores = pop$gerar(20000L))
    })

    n_d <- shiny::debounce(shiny::reactive(input$n), 250)
    k_d <- shiny::debounce(shiny::reactive(input$k), 250)

    sorteio <- shiny::reactive({
      input$sortear
      shiny::req(input$populacao, is.finite(n_d()), is.finite(k_d()))
      pop <- populacoes_tcl[[input$populacao]]
      n <- as.integer(n_d())
      k <- as.integer(k_d())
      list(
        pop = pop,
        n = n,
        k = k,
        medias = medias_amostrais(pop, n, k)
      )
    })

    output$media <- shiny::renderText(fmt_num(mean(sorteio()$medias), 3))
    output$media_desc <- shiny::renderText({
      sprintf(tr("Média da população (μ): %s", "Population mean (μ): %s"), fmt_num(sorteio()$pop$media, 3))
    })

    output$ep <- shiny::renderText(fmt_num(stats::sd(sorteio()$medias), 3))
    output$ep_desc <- shiny::renderText({
      s <- sorteio()
      sprintf(tr("Previsto pela teoria (σ/√n): %s", "Predicted by theory (σ/√n): %s"), fmt_num(s$pop$dp / sqrt(s$n), 3))
    })

    output$grafico_pop <- shiny::renderPlot({
      pa <- pop_amostra()
      pal <- paleta_modo(modo())
      limites <- stats::quantile(pa$valores, c(0.001, 0.995))

      ggplot2::ggplot(data.frame(x = pa$valores), ggplot2::aes(x = x)) +
        ggplot2::geom_histogram(ggplot2::aes(y = ggplot2::after_stat(density)), bins = 60, fill = paleta_modo(modo())$neutro, colour = pal$fundo) +
        ggplot2::geom_vline(xintercept = pa$pop$media, linetype = "dashed", colour = pal$linha) +
        ggplot2::coord_cartesian(xlim = limites) +
        ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
        ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
        ggplot2::labs(
          title    = tr("População", "Population"),
          subtitle = sprintf("μ = %s | σ = %s", fmt_num(pa$pop$media, 2), fmt_num(pa$pop$dp, 2)),
          x = tr("Valor", "Value"), y = tr("Densidade", "Density"),
          caption  = tr("Tracejado: média da população", "Dashed: population mean")
        ) +
        tema_grafico(modo())
    }, alt = shiny::reactive(tr("Histograma da população escolhida", "Histogram of the chosen population")))

    output$grafico_medias <- shiny::renderPlot({
      s <- sorteio()
      pal <- paleta_modo(modo())
      ep <- s$pop$dp / sqrt(s$n)
      grade <- seq(min(s$medias), max(s$medias), length.out = 400)
      curva <- data.frame(x = grade, y = stats::dnorm(grade, mean = s$pop$media, sd = ep))

      ggplot2::ggplot(data.frame(x = s$medias), ggplot2::aes(x = x)) +
        ggplot2::geom_histogram(ggplot2::aes(y = ggplot2::after_stat(density)), bins = 40, fill = paleta_modo(modo())$destaque, colour = pal$fundo, alpha = 0.85) +
        ggplot2::geom_line(data = curva, ggplot2::aes(x = x, y = y), linewidth = 1.1, colour = paleta_modo(modo())$referencia) +
        ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
        ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
        ggplot2::labs(
          title    = tr("Distribuição das médias amostrais", "Distribution of the sample means"),
          subtitle = sprintf(tr("%s amostras de tamanho n = %d", "%s samples of size n = %d"), fmt_num(s$k, 0), s$n),
          x = tr("Média da amostra", "Sample mean"), y = tr("Densidade", "Density"),
          caption  = com_cores(tr("Curva {referencia_f}: normal prevista pelo TCL", "{Referencia} curve: normal predicted by the CLT"), modo())
        ) +
        tema_grafico(modo())
    }, alt = shiny::reactive(tr(
      "Histograma das médias amostrais com a curva normal prevista pelo TCL",
      "Histogram of the sample means with the normal curve predicted by the CLT"
    )))
  })
}
