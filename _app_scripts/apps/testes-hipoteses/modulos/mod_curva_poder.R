# =============================================================================
# Script:  mod_curva_poder.R (Aba 3: Função poder, otimalidade e tamanho n)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-03
#
# Entrada:
#   - Tamanho amostral base n, significância α, alternativa, distribuição (Z vs.
#     t não central), efeito mínimo Δ, poder desejado e opção de comparação UMP
# Saída:
#   - Curvas da função poder π(μ) para n/2, n e 2n (ou comparação dos 3 testes
#     da Fig. 8.3.3 de Casella & Berger) e cálculo exato de n mínimo
# =============================================================================

texto_curva_poder <- function() {
  tr(
    shiny::withMathJax(
      shiny::p(
        "Em vez de olhar um único ponto alternativo, a função poder — denotada \\(\\pi(\\mu) = 1 - \\beta(\\mu)\\) em",
        "Morettin e Bussab (seções 12.2 e 12.7, pp. 335 e 344–347) e como \\(\\pi(\\theta)\\) em Wooldridge (apêndice C.6, p. 779), e",
        "\\(\\beta(\\theta)\\) em",
        "Casella e Berger (seção 8.3.1, Definição 8.3.1) — entrega a probabilidade \\(P_\\mu(\\text{rejeitar } H_0)\\) ao",
        "longo de todo o eixo paramétrico. Um teste ideal valeria \\(0\\) em \\(\\Theta_0\\) e \\(1\\) fora dele;",
        "com amostra finita, controla-se o tamanho \\(\\sup_{\\theta \\in \\Theta_0} P_\\theta(\\text{rejeitar } H_0) = \\alpha\\)",
        "(Casella e Berger, Definições 8.3.5 e 8.3.6) e busca-se inclinar a curva o mais rápido possível rumo a \\(1\\)",
        "em \\(\\Theta_0^c\\). À medida que \\(n\\) cresce, a curva em formato de funil invertido fecha-se em torno de",
        "\\(\\mu_0\\) (Morettin e Bussab, Exemplos 12.2 e 12.4, Figura 12.9), tornando o teste consistente:",
        "\\(\\pi(\\mu) \\to 1\\) para qualquer \\(\\mu \\neq \\mu_0\\) quando \\(n \\to \\infty\\) (Wooldridge, apêndice C.6, p. 789)."
      ),
      shiny::p(
        "Para comparar procedimentos de mesmo nível \\(\\alpha\\), o Lema de Neyman-Pearson (Casella e Berger, Teorema",
        "8.3.12 e Corolário 8.3.13) prova que rejeitar para valores grandes da razão de verossimilhanças gera o teste",
        "uniformemente mais poderoso (UMP) entre duas hipóteses simples. Em famílias com razão de verossimilhanças",
        "monótona na estatística suficiente — como a normal, a binomial e a Poisson —, o Teorema de Karlin-Rubin",
        "(Definição 8.3.16 e Teorema 8.3.17) estende essa otimalidade para hipóteses unilaterais compostas,",
        "\\(H_0: \\mu \\le \\mu_0\\) contra \\(H_1: \\mu > \\mu_0\\). No entanto, para a alternativa bilateral",
        "\\(H_1: \\mu \\neq \\mu_0\\), não existe teste UMP (Exemplo 8.3.19): o teste unilateral à direita supera",
        "levemente o bilateral em \\(\\mu > \\mu_0\\) porque concentra todo \\(\\alpha\\) numa só cauda, mas paga o",
        "preço de afundar abaixo de \\(\\alpha\\) em \\(\\mu < \\mu_0\\). Exigindo que o teste seja não viesado",
        "(num teste de tamanho \\(\\alpha\\), \\(\\pi(\\mu) \\ge \\alpha\\) fora de \\(H_0\\); Definição 8.3.9), o teste bilateral simétrico passa a ser o",
        "UMP não viesado (Exemplo 8.3.20, Figura 8.3.3). Esses resultados supõem \\(\\sigma\\) conhecido. Com",
        "\\(\\sigma\\) estimado (opção \\(t\\)), \\(\\sigma\\) vira parâmetro de perturbação e o Teorema de Karlin-Rubin",
        "deixa de se aplicar; por isso, nesse modo o gráfico compara os três testes \\(t\\) sem chamá-los de UMP."
      ),
      shiny::p(
        "Na etapa de planejamento do estudo, inverter a função poder determina o menor \\(n\\) capaz de garantir poder",
        "\\(1 - \\beta^*\\) num deslocamento substantivamente relevante \\(\\Delta = |\\mu_1 - \\mu_0|\\) (Morettin e",
        "Bussab, seção 12.7, p. 347, e Problema 12.30; Casella e Berger, Exemplo 8.3.4). Agresti e Finlay (seção 6.6,",
        "pp. 168–169) mostram que \\(\\beta\\) cai com \\(n\\) e remetem a Cohen (1988) para esse cálculo.",
        "Sob \\(\\sigma\\) conhecido, a aproximação analítica \\(n \\ge [(z_{\\text{crit}} + z_{\\beta^*})\\sigma/\\Delta]^2\\)",
        "mostra que cortar pela metade o efeito mínimo \\(\\Delta\\) quadruplica o tamanho de amostra exigido; quando",
        "\\(\\sigma\\) é estimado por \\(S\\), a distribuição \\(t\\) não central pede alguns graus de liberdade",
        "adicionais em amostras pequenas."
      ),
      shiny::p(
        class = "mb-0",
        shiny::strong("Experimente:"),
        " marque a opção \"Comparar testes unilaterais UMP vs. bilateral\" com \\(n = 25\\) e \\(\\alpha = 5\\%\\) para",
        "reproduzir o padrão da Figura 8.3.3 de Casella e Berger e ver onde o unilateral vence de leve numa direção enquanto",
        "colapsa a zero na direção oposta. Depois desmarque a caixa, fixe \\(n = 10\\) e alterne entre \\(Z\\) e",
        "\\(t\\) não central para observar a perda de poder causada pela estimação de \\(\\sigma\\)."
      )
    ),
    shiny::withMathJax(
      shiny::p(
        "Rather than inspecting a single alternative value, the power function — written \\(\\pi(\\mu) = 1 - \\beta(\\mu)\\)",
        "in Morettin and Bussab (sections 12.2 and 12.7, pp. 335 and 344–347) and as \\(\\pi(\\theta)\\) in Wooldridge (appendix C.6, p. 779),",
        "and \\(\\beta(\\theta)\\)",
        "in Casella and Berger (section 8.3.1, Definition 8.3.1) — traces \\(P_\\mu(\\text{reject } H_0)\\) across the entire",
        "parameter axis. An ideal test would equal \\(0\\) on \\(\\Theta_0\\) and \\(1\\) outside it; in finite samples,",
        "one fixes the size \\(\\sup_{\\theta \\in \\Theta_0} P_\\theta(\\text{reject } H_0) = \\alpha\\) (Casella and",
        "Berger, Definitions 8.3.5 and 8.3.6) and seeks the steepest rise toward \\(1\\) on \\(\\Theta_0^c\\). As",
        "\\(n\\) grows, the curve tightens around \\(\\mu_0\\) (Morettin and Bussab, Examples 12.2 and 12.4, Figure 12.9),",
        "making the test consistent: \\(\\pi(\\mu) \\to 1\\) for every \\(\\mu \\neq \\mu_0\\) as \\(n \\to \\infty\\)",
        "(Wooldridge, appendix C.6, p. 789)."
      ),
      shiny::p(
        "To compare level-\\(\\alpha\\) rules, the Neyman-Pearson Lemma (Casella and Berger, Theorem 8.3.12 and Corollary",
        "8.3.13) proves that rejecting for large likelihood ratios yields the uniformly most powerful (UMP) test between",
        "two simple hypotheses. In families with a monotone likelihood ratio in a sufficient statistic — including the",
        "normal, binomial and Poisson — the Karlin-Rubin Theorem (Definition 8.3.16 and Theorem 8.3.17) extends UMP",
        "optimality to one-sided composite hypotheses, \\(H_0: \\mu \\le \\mu_0\\) versus \\(H_1: \\mu > \\mu_0\\). For",
        "the two-sided alternative \\(H_1: \\mu \\neq \\mu_0\\), however, no UMP test exists (Example 8.3.19): the",
        "right-sided UMP test edges out the two-sided test when \\(\\mu > \\mu_0\\) by putting all \\(\\alpha\\) in one",
        "tail, yet drops below \\(\\alpha\\) whenever \\(\\mu < \\mu_0\\). Once unbiasedness is required",
        "(for a size-\\(\\alpha\\) test, \\(\\pi(\\mu) \\ge \\alpha\\) outside \\(H_0\\); Definition 8.3.9), the symmetric two-sided test becomes",
        "UMP unbiased (Example 8.3.20, Figure 8.3.3). These results assume known \\(\\sigma\\). With \\(\\sigma\\)",
        "estimated (the \\(t\\) option), \\(\\sigma\\) becomes a nuisance parameter and the Karlin-Rubin Theorem no",
        "longer applies, so in that mode the plot compares the three \\(t\\) tests without calling them UMP."
      ),
      shiny::p(
        "During study design, inverting the power function gives the smallest \\(n\\) achieving target power",
        "\\(1 - \\beta^*\\) at a substantively meaningful shift \\(\\Delta = |\\mu_1 - \\mu_0|\\) (Morettin and Bussab,",
        "section 12.7, p. 347, and Problem 12.30; Casella and Berger, Example 8.3.4). Agresti and Finlay (section 6.6,",
        "pp. 168–169) show that \\(\\beta\\) falls as \\(n\\) grows and refer to Cohen (1988) for this computation.",
        "With known \\(\\sigma\\), the closed-form approximation \\(n \\ge [(z_{\\text{crit}} + z_{\\beta^*})\\sigma/\\Delta]^2\\)",
        "shows that halving the target effect \\(\\Delta\\) quadruples the required sample size; when \\(\\sigma\\) is",
        "estimated by \\(S\\), the noncentral \\(t\\) distribution requires a few extra observations in small samples."
      ),
      shiny::p(
        class = "mb-0",
        shiny::strong("Try it:"),
        " check \"Compare one-sided UMP vs. two-sided tests\" at \\(n = 25\\) and \\(\\alpha = 5\\%\\) to reproduce",
        "the pattern of Casella and Berger's Figure 8.3.3 and see how each one-sided test wins slightly on its own side while",
        "collapsing toward zero on the opposite side. Then uncheck it, set \\(n = 10\\) and toggle between \\(Z\\) and",
        "noncentral \\(t\\) to see the small-sample power cost of estimating \\(\\sigma\\)."
      )
    )
  )
}

cuidados_curva_poder <- function() {
  tr(
    list(
      "Diferença de símbolos entre os livros" = paste(
        "Morettin e Bussab (seções 12.2, p. 335, e 12.7) chamam β(μ) = P(aceitar H₀ | μ) de função característica de",
        "operação (função CO), igual à probabilidade de erro tipo II quando μ está em H₁, e π(μ) = 1 − β(μ) de função",
        "poder; Wooldridge (apêndice C.6,",
        "p. 779) escreve o poder como π(θ) = 1 − P(tipo II | θ), sem símbolo próprio para o erro tipo II; Casella e Berger (Definição 8.3.1) chamam a própria função poder de β(θ); e Agresti e Finlay reservam π para",
        "a proporção populacional."
      ),
      "Tamanho vs. nível do teste" = paste(
        "Casella e Berger (Definições 8.3.5 e 8.3.6) distinguem tamanho (supremo em Θ₀ igual a α) de nível (supremo ≤ α);",
        "em variáveis discretas (Exemplo 8.3.14) ou testes interseção-união (Teorema 8.3.23), o tamanho real pode ficar",
        "estritamente abaixo de α."
      ),
      "Custo de estimar σ em amostras pequenas" = paste(
        "com σ desconhecido, o corte t_{n−1} é maior que z e o denominador S oscila, de modo que o poder sob a",
        "distribuição t não central fica abaixo do poder normal Z até que n seja moderado."
      ),
      "Poder observado não acrescenta informação" = shiny::tagList(
        "calcular o poder ", shiny::em("post hoc"), " substituindo Δ pela própria estimativa amostral apenas reescreve o valor-p já obtido.",
        " O poder que interessa é o calculado em valores de importância prática, fixados antes da coleta; Agresti e Finlay",
        " (seção 6.6, p. 169) lembram que muitas agências de fomento exigem poder de ao menos 0,80 nesses valores."
      )
    ),
    list(
      "Notation clash across textbooks" = paste(
        "Morettin and Bussab (sections 12.2, p. 335, and 12.7) call β(μ) = P(accept H₀ | μ) the operating characteristic",
        "(OC) function, which equals the type II error probability when μ lies in H₁, and π(μ) = 1 − β(μ) the power",
        "function; Wooldridge (appendix C.6,",
        "p. 779) writes power as π(θ) = 1 − P(Type II | θ), with no dedicated symbol for type II error; Casella and Berger (Definition 8.3.1) denote the power function itself by β(θ); and Agresti and Finlay",
        "reserve π for a population proportion."
      ),
      "Size vs. level of a test" = paste(
        "Casella and Berger (Definitions 8.3.5 and 8.3.6) distinguish size (supremum over Θ₀ equal to α) from level",
        "(supremum ≤ α); for discrete distributions (Example 8.3.14) or intersection-union tests (Theorem 8.3.23),",
        "actual size can sit strictly below α."
      ),
      "Cost of estimating σ in small samples" = paste(
        "when σ is unknown, the t_{n−1} cutoff exceeds z and the denominator S fluctuates, so exact noncentral-t power",
        "sits below known-σ normal Z power until n becomes moderate."
      ),
      "Observed (post-hoc) power adds no new evidence" = paste(
        "plugging the sample estimate into Δ after data collection merely repackages the observed p-value. The power",
        "that matters is computed at values of practical importance, set before data collection; Agresti and Finlay",
        "(section 6.6, p. 169) note that many funding agencies require power of at least 0.80 at those values."
      )
    )
  )
}

mod_curva_poder_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 335,
      shiny::sliderInput(ns("n_pod"), tr("Tamanho amostral base n (μ₀ = 50, σ = 6)", "Base sample size n (μ₀ = 50, σ = 6)"), min = 8, max = 120, value = 25, step = 2),
      shiny::sliderInput(ns("alpha_pod"), tr("Significância α", "Significance α"), min = 0.01, max = 0.15, value = 0.05, step = 0.01),
      shiny::radioButtons(
        ns("alt_pod"),
        tr("Hipótese alternativa H₁", "Alternative hypothesis H₁"),
        choices = stats::setNames(
          c("bilateral", "maior", "menor"),
          c(
            tr("≠ (bilateral)", "≠ (two-sided)"),
            tr("> (à direita)", "> (right)"),
            tr("< (à esquerda)", "< (left)")
          )
        ),
        selected = "bilateral",
        inline = TRUE
      ),
      shiny::radioButtons(
        ns("dist_pod"),
        tr("Estatística e variância", "Statistic and variance"),
        choices = stats::setNames(
          c("z", "t"),
          c(
            tr("Normal Z (σ = 6 conhecido)", "Normal Z (known σ = 6)"),
            tr("Student t não central (σ estimado por S)", "Noncentral Student t (σ estimated by S)")
          )
        ),
        selected = "z"
      ),
      shiny::checkboxInput(
        ns("mostrar_ump"),
        tr("Comparar testes unilaterais UMP vs. bilateral (Casella & Berger, Fig. 8.3.3)", "Compare one-sided UMP vs. two-sided tests (Casella & Berger, Fig. 8.3.3)"),
        value = FALSE
      ),
      shiny::hr(),
      shiny::h6(class = "mb-1", tr("Planejamento de tamanho amostral", "Sample-size planning")),
      shiny::sliderInput(ns("delta_alvo"), tr("Efeito mínimo de interesse Δ = |μ₁ − μ₀|", "Minimum effect of interest Δ = |μ₁ − μ₀|"), min = 1.0, max = 6.0, value = 3.0, step = 0.5),
      shiny::sliderInput(ns("poder_alvo"), tr("Poder desejado (1 − β*)", "Target power (1 − β*)"), min = 0.70, max = 0.95, value = 0.80, step = 0.05)
    ),
    bslib::layout_columns(
      fill = FALSE,
      bslib::value_box(
        title = shiny::textOutput(ns("vb_pod_atual_titulo")),
        value = shiny::textOutput(ns("vb_pod_atual")),
        shiny::textOutput(ns("vb_pod_atual_sub")),
        theme = "primary"
      ),
      bslib::value_box(
        title = shiny::textOutput(ns("vb_n_plan_titulo")),
        value = shiny::textOutput(ns("vb_n_plan")),
        shiny::textOutput(ns("vb_n_plan_sub")),
        theme = "info"
      ),
      bslib::value_box(
        title = tr("Poder no valor nulo π(50)", "Power at null value π(50)"),
        value = shiny::textOutput(ns("vb_pod_nulo")),
        shiny::textOutput(ns("vb_pod_nulo_sub")),
        theme = NULL
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(shiny::textOutput(ns("titulo_curva_poder"))),
        bslib::card_body(shiny::plotOutput(ns("grafico_curva_poder"), height = "380px"))
      ),
      bslib::card(
        bslib::card_header(shiny::textOutput(ns("titulo_tabela_poder"))),
        bslib::card_body(shiny::uiOutput(ns("tabela_curva_poder")))
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(texto_curva_poder())
      ),
      cartao_cuidados(tr("Cuidados", "Watch out"), cuidados_curva_poder())
    )
  )
}

mod_curva_poder_server <- function(id, modo = shiny::reactive("light")) {
  shiny::moduleServer(id, function(input, output, session) {
    n_deb <- shiny::debounce(shiny::reactive(input$n_pod), 200)

    plan <- shiny::reactive({
      shiny::req(
        is.finite(input$delta_alvo), is.finite(input$alpha_pod),
        is.finite(input$poder_alvo), input$alt_pod, input$dist_pod
      )
      planejar_n_poder(
        delta = input$delta_alvo, sigma = 6, alpha = input$alpha_pod,
        poder_alvo = input$poder_alvo, alt = input$alt_pod, dist = input$dist_pod
      )
    })

    dados_curvas <- shiny::reactive({
      shiny::req(is.finite(n_deb()), is.finite(input$alpha_pod), input$alt_pod, input$dist_pod)
      if (isTRUE(input$mostrar_ump)) {
        comparar_ump_bilateral(50, 6, n_deb(), input$alpha_pod, input$dist_pod)
      } else {
        curva_poder_n(50, 6, n_deb(), input$alpha_pod, input$alt_pod, input$dist_pod)
      }
    })

    ns_atuais <- shiny::reactive({
      shiny::req(is.finite(n_deb()))
      n <- as.integer(round(n_deb()))
      sort(unique(as.integer(c(max(4L, round(n / 2)), n, n * 2L))))
    })

    output$vb_pod_atual_titulo <- shiny::renderText({
      pl <- plan()
      sprintf(tr("Poder em μ = %s (com n = %d)", "Power at μ = %s (with n = %d)"), fmt_num(pl$mu_alvo, 1), as.integer(round(n_deb())))
    })

    output$vb_pod_atual <- shiny::renderText({
      pl <- plan()
      pod <- poder_vetor_media(pl$mu_alvo, 50, 6, n_deb(), input$alpha_pod, input$alt_pod, input$dist_pod)
      fmt_pct(pod, 1)
    })

    output$vb_pod_atual_sub <- shiny::renderText({
      pl <- plan()
      ns <- ns_atuais()
      pods <- purrr::map_dbl(ns, \(nk) poder_vetor_media(pl$mu_alvo, 50, 6, nk, input$alpha_pod, input$alt_pod, input$dist_pod))
      paste(sprintf("n=%d: %s", ns, fmt_pct(pods, 0)), collapse = " | ")
    })

    output$vb_n_plan_titulo <- shiny::renderText({
      sprintf(
        tr("n mínimo para poder ≥ %s (Δ = %s)", "Minimum n for power ≥ %s (Δ = %s)"),
        fmt_pct(input$poder_alvo, 0), fmt_num(input$delta_alvo, 1)
      )
    })

    output$vb_n_plan <- shiny::renderText(sprintf("n = %d", plan()$n_min))

    output$vb_n_plan_sub <- shiny::renderText({
      pl <- plan()
      sprintf(
        tr("Poder exato obtido: %s (fórmula Z contínua: %s)", "Exact power achieved: %s (continuous Z formula: %s)"),
        fmt_pct(pl$poder_obtido, 1), fmt_num(pl$n_aprox_z, 1)
      )
    })

    output$vb_pod_nulo <- shiny::renderText(fmt_pct(input$alpha_pod, 1))
    output$vb_pod_nulo_sub <- shiny::renderText({
      if (identical(input$dist_pod, "t")) {
        tr("Tamanho exato α sob distribuição t", "Exact size α under Student's t")
      } else {
        tr("Tamanho exato α sob normalidade", "Exact size α under normality")
      }
    })

    output$titulo_curva_poder <- shiny::renderText({
      if (isTRUE(input$mostrar_ump) && identical(input$dist_pod, "t")) {
        sprintf(
          tr("Comparação entre testes t unilaterais e bilateral (n = %d, σ estimado)", "Comparison of one-sided and two-sided t tests (n = %d, σ estimated)"),
          as.integer(round(n_deb()))
        )
      } else if (isTRUE(input$mostrar_ump)) {
        sprintf(
          tr("Comparação entre testes unilaterais UMP e bilateral simétrico (n = %d)", "Comparison of one-sided UMP tests and symmetric two-sided test (n = %d)"),
          as.integer(round(n_deb()))
        )
      } else {
        tr("Função poder π(μ) = P(rejeitar H₀ | μ) para três tamanhos amostrais", "Power function π(μ) = P(reject H₀ | μ) across three sample sizes")
      }
    })

    output$grafico_curva_poder <- shiny::renderPlot({
      df <- dados_curvas()
      pl <- plan()
      pal <- paleta_modo(modo())

      if (isTRUE(input$mostrar_ump)) {
        niveis <- levels(df$teste)
        cores <- stats::setNames(c(pal$destaque, pal$referencia, pal$apoio), niveis)
        tipos <- stats::setNames(c("solid", "dashed", "dotdash"), niveis)
        g <- ggplot2::ggplot(df, ggplot2::aes(x = mu, y = poder, colour = teste, linetype = teste)) +
          ggplot2::geom_hline(yintercept = input$alpha_pod, colour = pal$secundario, linetype = "dotted", linewidth = 0.8) +
          ggplot2::geom_vline(xintercept = 50, colour = pal$secundario, linetype = "dotted", linewidth = 0.8) +
          ggplot2::geom_line(linewidth = 1.05) +
          ggplot2::scale_colour_manual(values = cores) +
          ggplot2::scale_linetype_manual(values = tipos) +
          ggplot2::labs(
            title = if (identical(input$dist_pod, "t")) {
              tr("Testes t: o mesmo padrão da Fig. 8.3.3, sem rótulo UMP", "t tests: same pattern as Fig. 8.3.3, without the UMP label")
            } else {
              tr("Sem UMP bilateral (Casella & Berger, Fig. 8.3.3)", "No two-sided UMP (Casella & Berger, Fig. 8.3.3)")
            },
            subtitle = sprintf(
              tr("n = %d, α = %s: cada unilateral vence no seu lado, mas cai abaixo de α no oposto", "n = %d, α = %s: each one-sided test leads on its side yet drops below α on the other"),
              as.integer(round(n_deb())), fmt_pct(input$alpha_pod, 0)
            ),
            x = tr("Média populacional verdadeira μ", "True population mean μ"),
            y = tr("Poder π(μ)", "Power π(μ)"),
            caption = if (identical(input$dist_pod, "t")) {
              tr("Pontilhadas: μ = 50 e nível α | Com σ estimado, Karlin-Rubin não se aplica", "Dotted lines: μ = 50 and level α | With σ estimated, Karlin-Rubin does not apply")
            } else {
              tr("Pontilhadas: μ = 50 e nível α | O bilateral simétrico é UMP entre os testes não viesados", "Dotted lines: μ = 50 and level α | The symmetric two-sided test is UMP among unbiased tests")
            },
            colour = NULL, linetype = NULL
          )
      } else {
        niveis <- levels(df$n_rot)
        cores <- stats::setNames(c(pal$apoio, pal$destaque, pal$referencia)[seq_along(niveis)], niveis)
        tipos <- stats::setNames(c("dashed", "solid", "dotdash")[seq_along(niveis)], niveis)
        g <- ggplot2::ggplot(df, ggplot2::aes(x = mu, y = poder, colour = n_rot, linetype = n_rot)) +
          ggplot2::geom_hline(yintercept = input$alpha_pod, colour = pal$secundario, linetype = "dotted", linewidth = 0.8) +
          ggplot2::geom_hline(yintercept = input$poder_alvo, colour = pal$neutro, linetype = "dashed", linewidth = 0.75) +
          ggplot2::geom_vline(xintercept = 50, colour = pal$secundario, linetype = "dotted", linewidth = 0.8) +
          ggplot2::geom_vline(xintercept = pl$mu_alvo, colour = pal$linha, linetype = "dotted", linewidth = 0.75) +
          ggplot2::geom_line(linewidth = 1.05) +
          ggplot2::scale_colour_manual(values = cores) +
          ggplot2::scale_linetype_manual(values = tipos) +
          ggplot2::labs(
            title = sprintf(
              tr("Curvas de poder em torno de μ = 50 (%s)", "Power curves around μ = 50 (%s)"),
              if (identical(input$dist_pod, "t")) tr("t não central", "noncentral t") else "Z"
            ),
            subtitle = sprintf(
              tr("Alvo μ = %s (Δ = %s) e meta de poder = %s → requer n ≥ %d", "Target μ = %s (Δ = %s) and target power = %s → requires n ≥ %d"),
              fmt_num(pl$mu_alvo, 1), fmt_num(pl$delta, 1), fmt_pct(input$poder_alvo, 0), pl$n_min
            ),
            x = tr("Média populacional verdadeira μ", "True population mean μ"),
            y = tr("Poder π(μ)", "Power π(μ)"),
            caption = tr("Em μ = 50 todas as curvas valem α; crescer n estreita o vale de não rejeição", "At μ = 50 all curves equal α; increasing n narrows the non-rejection trough"),
            colour = NULL, linetype = NULL
          )
      }

      g +
        ggplot2::coord_cartesian(ylim = c(0, 1.02)) +
        ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
        ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
        tema_grafico(modo()) +
        ggplot2::theme(legend.position = "top", legend.justification = "left")
    }, alt = shiny::reactive({
      pl <- plan()
      sprintf(
        tr(
          "Gráfico da função poder em torno de mu0 = 50 com n base %d, alfa %s e n mínimo planejado %d.",
          "Power function plot around mu0 = 50 with base n = %d, alpha %s and planned minimum n = %d."
        ),
        as.integer(round(n_deb())), fmt_pct(input$alpha_pod, 0), pl$n_min
      )
    }))

    output$titulo_tabela_poder <- shiny::renderText({
      if (isTRUE(input$mostrar_ump)) {
        sprintf(tr("Poder comparado em pontos selecionados (n = %d)", "Power compared at selected points (n = %d)"), as.integer(round(n_deb())))
      } else {
        tr("Poder π(μ) e erro tipo II β(μ) por tamanho de amostra", "Power π(μ) and type II error β(μ) by sample size")
      }
    })

    output$tabela_curva_poder <- shiny::renderUI({
      d_abs <- input$delta_alvo
      pts <- c(50 - d_abs, 50 - d_abs / 2, 50, 50 + d_abs / 2, 50 + d_abs)

      if (isTRUE(input$mostrar_ump)) {
        n_uso <- as.integer(round(n_deb()))
        p_bi <- poder_vetor_media(pts, 50, 6, n_uso, input$alpha_pod, "bilateral", input$dist_pod)
        p_dir <- poder_vetor_media(pts, 50, 6, n_uso, input$alpha_pod, "maior", input$dist_pod)
        p_esq <- poder_vetor_media(pts, 50, 6, n_uso, input$alpha_pod, "menor", input$dist_pod)
        df <- data.frame(
          Mu = fmt_num(pts, 2),
          Bilateral = fmt_pct(p_bi, 1),
          Dir = fmt_pct(p_dir, 1),
          Esq = fmt_pct(p_esq, 1),
          stringsAsFactors = FALSE
        )
        names(df) <- c("μ", tr("Bilateral", "Two-sided"), tr("Unilat. >", "One-sided >"), tr("Unilat. <", "One-sided <"))
        return(tabela_html(df, c("num", "num", "num", "num")))
      }

      ns <- ns_atuais()
      colunas <- purrr::map(ns, \(nk) {
        fmt_pct(poder_vetor_media(pts, 50, 6, nk, input$alpha_pod, input$alt_pod, input$dist_pod), 1)
      })
      df <- data.frame(Mu = fmt_num(pts, 2), stringsAsFactors = FALSE)
      cols_n <- stats::setNames(colunas, paste0("n = ", ns))
      df <- cbind(df, as.data.frame(cols_n, check.names = FALSE, stringsAsFactors = FALSE))
      names(df)[1] <- "μ"
      tabela_html(df, rep("num", ncol(df)))
    })
  })
}
