# =============================================================================
# Script:  mod_ic_prop.R (Aba 3: IC para a proporção — Wald vs. Wilson e exatos)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-02
#
# Entrada:
#   - Tamanho amostral n, proporção verdadeira p, nível γ e contagem observada
#     (y em n, com presets dos livros)
# Saída:
#   - Curva serrilhada exata de probabilidade de cobertura em p ∈ (0, 1) para
#     Wald, escore de Wilson e Clopper-Pearson, mais calculadora para uma amostra
# =============================================================================

texto_ic_prop <- function() {
  tr(
    shiny::withMathJax(
      shiny::p(
        "Estimar uma proporção \\(p\\) (denotada \\(\\pi\\) em Agresti e Finlay) a partir de \\(Y \\sim \\text{Binomial}(n, p)\\)",
        "expõe a diferença entre probabilidade de cobertura num ponto e coeficiente de confiança, definido por Casella",
        "e Berger (Definições 9.1.4 e 9.1.5) como o ínfimo \\(\\inf_p P_p(p \\in [L(Y), U(Y)])\\). Como \\(Y\\) assume",
        "apenas \\(n + 1\\) valores inteiros, a cobertura exata \\(\\sum_{y=0}^n \\binom{n}{y} p^y (1-p)^{n-y} I(p \\in C(y))\\)",
        "forma uma curva serrilhada em função de \\(p\\), com saltos nos extremos dos intervalos. Casella e Berger",
        "mostram o mesmo serrilhado para a Poisson (seção 9.2.3, Figura 9.2.5) e para a binomial (Exemplo 10.4.7,",
        "Figura 10.4.2)."
      ),
      shiny::p(
        "O intervalo clássico de Wald, \\(\\hat{p} \\pm z_{\\alpha/2}\\sqrt{\\hat{p}(1 - \\hat{p})/n}\\) (Morettin e",
        "Bussab, seção 11.6; Agresti e Finlay, seção 5.2; Casella e Berger, eq. 10.4.8), substitui \\(p\\) por",
        "\\(\\hat{p}\\) tanto no centro quanto no erro padrão. Quando \\(n p\\) ou \\(n(1 - p)\\) é pequeno — fora da",
        "regra prática de ao menos 15 sucessos e 15 fracassos de Agresti e Finlay (seção 5.2, pp. 115–116) —, a",
        "dupla aproximação falha: em \\(y = 0\\) ou \\(y = n\\) o intervalo colapsa num único ponto, o que derruba",
        "a cobertura perto das bordas e reduz seu coeficiente de confiança a zero. Já o intervalo de escore proposto",
        "por Wilson (1927), base de ", shiny::code("stats::prop.test(correct = FALSE)"), ", inverte",
        "\\(|\\hat{p} - p|/\\sqrt{p(1 - p)/n} \\le z_{\\alpha/2}\\) mantendo \\(p\\) no denominador e resolvendo uma",
        "equação quadrática em \\(p\\) (Casella e Berger, Exemplos 10.4.2 e 10.4.6, eq. 10.4.7; Agresti e Finlay,",
        "Exercício 5.77). Com isso, a cobertura fica perto de \\(\\gamma\\) na maior parte de \\((0, 1)\\), embora",
        "ainda caia abaixo do nominal em trechos perto das bordas; Casella e Berger (Exemplo 10.4.7) recomendam,",
        "para \\(n\\) pequeno, a versão com correção de continuidade, a única das três que comparam a manter",
        "cobertura acima de \\(\\gamma\\)."
      ),
      shiny::p(
        "Duas alternativas aparecem com frequência na literatura aplicada. Agresti e Coull (1998) — adotados por",
        "Agresti e Finlay (seção 5.4, Exemplo 5.8, pp. 128–129) — mostram que aplicar a fórmula de Wald após somar",
        "2 sucessos e 2 fracassos artificiais (\\(\\tilde{p} = (y + 2)/(n + 4)\\)) aproxima o centro e a largura de",
        "Wilson com cálculo elementar. No polo oposto, o intervalo de Clopper e Pearson (1934), derivado em Casella",
        "e Berger (Exemplo 9.2.5, Teorema 9.2.14 e Miscellanea 9.5.2) pelo pivotamento da distribuição acumulada",
        "binomial, garante cobertura mínima \\(\\ge \\gamma\\) para todo \\(p\\), ainda que pague por essa garantia",
        "com intervalos mais largos e conservadores."
      ),
      shiny::p(
        class = "mb-0",
        shiny::strong("Experimente:"),
        " com \\(n = 25\\), \\(p = 0{,}08\\) e \\(\\gamma = 95\\%\\), veja a curva de Wald afundar para \\(87{,}3\\%\\)",
        "enquanto Wilson e Agresti-Coull ficam em \\(95{,}5\\%\\) e Clopper-Pearson em \\(98{,}8\\%\\). Em seguida,",
        "no cartão de amostra observada, alterne do Exemplo 5.8 (\\(y = 0\\) em \\(n = 20\\), em que Wald dá",
        "\\([0;\\,0]\\) e Wilson \\([0;\\,0{,}161]\\)) para o Exemplo 5.1 (\\(y = 396\\) em \\(n = 1.200\\)) e",
        "confira os quatro intervalos coincidindo até a segunda casa decimal."
      )
    ),
    shiny::withMathJax(
      shiny::p(
        "Estimating a proportion \\(p\\) (written \\(\\pi\\) in Agresti and Finlay) from \\(Y \\sim \\text{Binomial}(n, p)\\)",
        "highlights the distinction between coverage probability at one parameter value and the confidence coefficient,",
        "defined by Casella and Berger (Definitions 9.1.4 and 9.1.5) as the infimum \\(\\inf_p P_p(p \\in [L(Y), U(Y)])\\).",
        "Because \\(Y\\) takes only \\(n + 1\\) discrete values, exact coverage",
        "\\(\\sum_{y=0}^n \\binom{n}{y} p^y (1-p)^{n-y} I(p \\in C(y))\\) traces a jagged curve across \\(p\\),",
        "jumping whenever \\(p\\) crosses an interval endpoint. Casella and Berger show the same jagged pattern for",
        "the Poisson (section 9.2.3, Figure 9.2.5) and for the binomial (Example 10.4.7, Figure 10.4.2)."
      ),
      shiny::p(
        "The classic Wald interval, \\(\\hat{p} \\pm z_{\\alpha/2}\\sqrt{\\hat{p}(1 - \\hat{p})/n}\\) (Morettin and",
        "Bussab, section 11.6; Agresti and Finlay, section 5.2; Casella and Berger, eq. 10.4.8), plugs \\(\\hat{p}\\)",
        "into both the center and the standard error. Whenever \\(n p\\) or \\(n(1 - p)\\) is small — violating",
        "Agresti and Finlay's rule of thumb of at least 15 successes and 15 failures (section 5.2, pp. 115–116) —",
        "that double approximation breaks down: at \\(y = 0\\) or \\(y = n\\) the interval collapses to a single",
        "point, pulling coverage down near the boundaries and driving its confidence coefficient to zero. The score",
        "interval proposed by Wilson (1927), used in ", shiny::code("stats::prop.test(correct = FALSE)"), ", inverts",
        "\\(|\\hat{p} - p|/\\sqrt{p(1 - p)/n} \\le z_{\\alpha/2}\\) by keeping \\(p\\) in the denominator and solving",
        "a quadratic equation in \\(p\\) (Casella and Berger, Examples 10.4.2 and 10.4.6, eq. 10.4.7; Agresti and",
        "Finlay, Exercise 5.77). Its coverage thus stays close to \\(\\gamma\\) over most of \\((0, 1)\\), although",
        "it still dips below nominal in stretches near the boundaries; for small \\(n\\), Casella and Berger",
        "(Example 10.4.7) recommend the continuity-corrected version, the only one of the three they compare that",
        "keeps coverage above \\(\\gamma\\)."
      ),
      shiny::p(
        "Two alternatives appear widely in applied work. Agresti and Coull (1998) — presented in Agresti and Finlay",
        "(section 5.4, Example 5.8, pp. 128–129) — show that applying the Wald formula after adding 2 artificial",
        "successes and 2 failures (\\(\\tilde{p} = (y + 2)/(n + 4)\\)) closely approximates Wilson's center and width",
        "with hand-calculator arithmetic. At the opposite pole, the Clopper and Pearson (1934) interval, derived in",
        "Casella and Berger (Example 9.2.5, Theorem 9.2.14 and Miscellanea 9.5.2) by pivoting the discrete binomial",
        "CDF, guarantees coverage \\(\\ge \\gamma\\) for every \\(p\\), although it pays for that guarantee with wider,",
        "conservative intervals."
      ),
      shiny::p(
        class = "mb-0",
        shiny::strong("Try it:"),
        " at \\(n = 25\\), \\(p = 0.08\\) and \\(\\gamma = 95\\%\\), see Wald's exact coverage drop to \\(87.3\\%\\)",
        "while Wilson and Agresti-Coull sit at \\(95.5\\%\\) and Clopper-Pearson at \\(98.8\\%\\). Next, in the",
        "observed-sample card, switch from Example 5.8 (\\(y = 0\\) out of \\(n = 20\\), where Wald gives \\([0,\\,0]\\)",
        "and Wilson \\([0,\\,0.161]\\)) to Example 5.1 (\\(y = 396\\) out of \\(n = 1{,}200\\)) and confirm that all",
        "four intervals agree to two decimal places."
      )
    )
  )
}

cuidados_ic_prop <- function() {
  tr(
    list(
      "Discretude e cobertura serrilhada" = paste(
        "em variáveis discretas, nenhum procedimento sem aleatorização auxiliar atinge cobertura igual a γ em todo p;",
        "métodos aproximados oscilam em torno de γ, enquanto os exatos ficam sempre em γ ou acima (Casella e Berger, Miscellanea 9.5.2; Agresti e Coull, 1998)."
      ),
      "Wald conservador em Morettin e Bussab" = paste(
        "como p(1 − p) ≤ 1/4, Morettin e Bussab (seção 11.6) apresentam p̂ ± z · √(1/(4n)) como alternativa",
        "conservadora simples, embora ela continue simétrica em torno de p̂ e possa ultrapassar 0 ou 1 nas bordas."
      ),
      "Diferença entre R base e os livros-texto" = paste(
        "stats::prop.test() aplica o intervalo de Wilson (com correção de continuidade por padrão, Ex. 10.4.6 de",
        "Casella e Berger) e stats::binom.test() calcula Clopper-Pearson; nenhum dos dois devolve o Wald elementar dos livros introdutórios."
      )
    ),
    list(
      "Discreteness and jagged coverage" = paste(
        "for discrete data, no non-randomized procedure achieves coverage equal to γ at every p; approximate intervals",
        "oscillate around γ, whereas exact intervals always stay at or above it (Casella and Berger, Miscellanea 9.5.2; Agresti and Coull, 1998)."
      ),
      "Conservative Wald in Morettin and Bussab" = paste(
        "since p(1 − p) ≤ 1/4, Morettin and Bussab (section 11.6) also present p̂ ± z · √(1/(4n)) as a simple",
        "conservative bound, though it remains symmetric around p̂ and can cross 0 or 1 near the boundaries."
      ),
      "Base R functions vs. introductory textbooks" = paste(
        "stats::prop.test() computes Wilson's score interval (with continuity correction by default, Casella and",
        "Berger Ex. 10.4.6) and stats::binom.test() computes Clopper-Pearson; neither returns the elementary Wald interval."
      )
    )
  )
}

mod_ic_prop_ui <- function(id) {
  ns <- shiny::NS(id)
  pr_lista <- presets_amostra_prop()
  escolhas_pr <- stats::setNames(names(pr_lista), purrr::map_chr(pr_lista, "rotulo"))

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 335,
      shiny::h6(class = "mb-1", tr("1. Cobertura exata do método", "1. Exact method coverage")),
      shiny::sliderInput(ns("n_prop"), tr("Tamanho da amostra n", "Sample size n"), min = 10, max = 200, value = 25, step = 5),
      shiny::sliderInput(ns("p_prop"), tr("Proporção verdadeira p", "True proportion p"), min = 0.02, max = 0.98, value = 0.08, step = 0.02),
      shiny::sliderInput(ns("gama_prop"), tr("Nível nominal γ", "Nominal level γ"), min = 0.80, max = 0.99, value = 0.95, step = 0.01),
      shiny::checkboxInput(ns("mostrar_cp"), tr("Mostrar Clopper-Pearson no gráfico", "Show Clopper-Pearson on plot"), value = TRUE),
      shiny::hr(),
      shiny::h6(class = "mb-1", tr("2. Intervalos numa amostra (y em n)", "2. Intervals in one sample (y out of n)")),
      shiny::selectInput(ns("preset_prop"), tr("Exemplo dos livros", "Textbook example"), choices = escolhas_pr, selected = "af_5_8"),
      shiny::uiOutput(ns("nota_preset_prop")),
      bslib::layout_columns(
        col_widths = c(6, 6),
        shiny::numericInput(ns("y_obs"), tr("Sucessos y", "Successes y"), value = 0, min = 0, max = 5000, step = 1),
        shiny::numericInput(ns("n_obs"), tr("Amostra n", "Sample n"), value = 20, min = 1, max = 5000, step = 1)
      )
    ),
    bslib::layout_columns(
      fill = FALSE,
      bslib::value_box(
        title = tr("Cobertura exata: Wald", "Exact coverage: Wald"),
        value = shiny::textOutput(ns("vb_wald")),
        shiny::textOutput(ns("vb_wald_sub")),
        theme = "info"
      ),
      bslib::value_box(
        title = tr("Cobertura exata: Wilson (escore)", "Exact coverage: Wilson (score)"),
        value = shiny::textOutput(ns("vb_wilson")),
        shiny::textOutput(ns("vb_wilson_sub")),
        theme = "primary"
      ),
      bslib::value_box(
        title = tr("Contagens esperadas np e n(1 − p)", "Expected counts np and n(1 − p)"),
        value = shiny::textOutput(ns("vb_regra15")),
        shiny::textOutput(ns("vb_regra15_sub")),
        theme = NULL
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(tr("Curva exata de cobertura P_p(p ∈ IC) em função de p", "Exact coverage curve P_p(p ∈ CI) across p")),
        bslib::card_body(shiny::plotOutput(ns("grafico_prop"), height = "380px"))
      ),
      shiny::div(
        bslib::card(
          bslib::card_header(tr("Desempenho exato no ponto (n, p, γ)", "Exact performance at (n, p, γ)")),
          bslib::card_body(shiny::uiOutput(ns("tabela_prop")))
        ),
        bslib::card(
          bslib::card_header(shiny::textOutput(ns("titulo_amostra_obs"))),
          bslib::card_body(shiny::uiOutput(ns("tabela_amostra_obs")))
        )
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(texto_ic_prop())
      ),
      cartao_cuidados(tr("Cuidados", "Watch out"), cuidados_ic_prop())
    )
  )
}

mod_ic_prop_server <- function(id, modo = shiny::reactive("light")) {
  shiny::moduleServer(id, function(input, output, session) {
    n_deb <- shiny::debounce(shiny::reactive(input$n_prop), 200)

    aplicar_preset_prop <- function(chave) {
      pr_all <- presets_amostra_prop()
      if (identical(chave, "livre") || is.null(pr_all[[chave]])) return(invisible(NULL))
      pr <- pr_all[[chave]]
      shiny::updateNumericInput(session, "y_obs", value = pr$y)
      shiny::updateNumericInput(session, "n_obs", value = pr$n)
      shiny::updateSliderInput(session, "gama_prop", value = pr$gama)
    }

    shiny::observeEvent(input$preset_prop, ignoreInit = TRUE, {
      shiny::req(input$preset_prop)
      aplicar_preset_prop(input$preset_prop)
    })

    shiny::observeEvent(input$restaurar_preset_prop, {
      shiny::req(input$preset_prop)
      aplicar_preset_prop(input$preset_prop)
    })

    preset_prop_intacto <- function(pr) {
      isTRUE(input$y_obs == pr$y) &&
        isTRUE(input$n_obs == pr$n) &&
        isTRUE(abs(input$gama_prop - pr$gama) < 1e-6)
    }

    output$nota_preset_prop <- shiny::renderUI({
      shiny::req(input$preset_prop)
      if (identical(input$preset_prop, "livre")) return(NULL)
      pr <- presets_amostra_prop()[[input$preset_prop]]
      if (is.null(pr)) return(NULL)
      if (!preset_prop_intacto(pr)) {
        return(shiny::p(
          class = "small text-muted mb-2",
          tr("Parâmetros alterados em relação ao exemplo. ", "Parameters changed from the textbook example. "),
          shiny::actionLink(session$ns("restaurar_preset_prop"), tr("Restaurar exemplo", "Restore example"))
        ))
      }
      shiny::p(class = "small text-muted mb-2", pr$nota)
    })

    cob_ponto <- shiny::reactive({
      shiny::req(is.finite(n_deb()), is.finite(input$p_prop), is.finite(input$gama_prop))
      cobertura_exata_prop(n_deb(), input$p_prop, input$gama_prop)
    })

    curva <- shiny::reactive({
      shiny::req(is.finite(n_deb()), is.finite(input$gama_prop))
      curva_cobertura_prop(n_deb(), input$gama_prop, n_pontos = 240L)
    })

    amostra_obs <- shiny::reactive({
      shiny::validate(
        shiny::need(
          !is.null(input$n_obs) && is.finite(input$n_obs) && input$n_obs >= 1,
          tr("Informe um tamanho amostral n ≥ 1.", "Enter a sample size n ≥ 1.")
        ),
        shiny::need(
          !is.null(input$y_obs) && is.finite(input$y_obs) && input$y_obs >= 0 && input$y_obs <= input$n_obs,
          tr("Informe sucessos y entre 0 e n.", "Enter successes y between 0 and n.")
        )
      )
      shiny::req(is.finite(input$gama_prop))
      intervalos_amostra_prop(input$y_obs, input$n_obs, input$gama_prop)
    })

    output$vb_wald <- shiny::renderText(fmt_pct(cob_ponto()$wald["cobertura"], 1))
    output$vb_wald_sub <- shiny::renderText({
      c_pt <- cob_ponto()
      sprintf(
        tr("P(Y = 0 ou n) = %s | Nominal: %s", "P(Y = 0 or n) = %s | Nominal: %s"),
        fmt_pct(c_pt$prob_borda, 1), fmt_pct(c_pt$gama, 0)
      )
    })

    output$vb_wilson <- shiny::renderText(fmt_pct(cob_ponto()$wilson["cobertura"], 1))
    output$vb_wilson_sub <- shiny::renderText({
      c_pt <- cob_ponto()
      sprintf(
        tr("Agresti-Coull: %s | Clopper-Pearson: %s", "Agresti-Coull: %s | Clopper-Pearson: %s"),
        fmt_pct(c_pt$agresti_coull["cobertura"], 1),
        fmt_pct(c_pt$clopper_pearson["cobertura"], 1)
      )
    })

    output$vb_regra15 <- shiny::renderText({
      c_pt <- cob_ponto()
      sprintf("%s | %s", fmt_num(c_pt$np, 1), fmt_num(c_pt$nq, 1))
    })

    output$vb_regra15_sub <- shiny::renderText({
      if (cob_ponto()$regra_15) {
        tr("Regra ≥ 15 atendida nas duas categorias", "Rule ≥ 15 met in both categories")
      } else {
        tr("Abaixo de 15 em pelo menos uma categoria (evite Wald)", "Below 15 in at least one category (avoid Wald)")
      }
    })

    output$grafico_prop <- shiny::renderPlot({
      cv <- curva()
      c_pt <- cob_ponto()
      pal <- paleta_modo(modo())

      rot_wald <- "Wald"
      rot_wilson <- tr("Wilson (escore)", "Wilson (score)")
      rot_cp <- tr("Clopper-Pearson (exato)", "Clopper-Pearson (exact)")

      niveis <- if (isTRUE(input$mostrar_cp)) c(rot_wald, rot_wilson, rot_cp) else c(rot_wald, rot_wilson)
      df_l <- rbind(
        data.frame(p = cv$p, cob = cv$wald, metodo = rot_wald, stringsAsFactors = FALSE),
        data.frame(p = cv$p, cob = cv$wilson, metodo = rot_wilson, stringsAsFactors = FALSE),
        if (isTRUE(input$mostrar_cp)) data.frame(p = cv$p, cob = cv$clopper_pearson, metodo = rot_cp, stringsAsFactors = FALSE)
      )
      df_l$metodo <- factor(df_l$metodo, levels = niveis)

      pts_p <- data.frame(
        p = c(c_pt$p_verd, c_pt$p_verd),
        cob = c(c_pt$wald["cobertura"], c_pt$wilson["cobertura"]),
        metodo = factor(c(rot_wald, rot_wilson), levels = niveis)
      )

      cores_m <- stats::setNames(
        c(pal$referencia, pal$destaque, pal$apoio)[seq_along(niveis)],
        niveis
      )
      tipos_m <- stats::setNames(
        c("solid", "solid", "dashed")[seq_along(niveis)],
        niveis
      )

      min_y <- min(0.50, min(df_l$cob) - 0.03)

      ggplot2::ggplot(df_l, ggplot2::aes(x = p, y = cob, colour = metodo, linetype = metodo)) +
        ggplot2::geom_hline(yintercept = c_pt$gama, colour = pal$linha, linetype = "dotted", linewidth = 0.85) +
        ggplot2::geom_vline(xintercept = c_pt$p_verd, colour = pal$neutro, linetype = "dashed", linewidth = 0.75) +
        ggplot2::geom_line(linewidth = 0.9) +
        ggplot2::geom_point(data = pts_p, size = 2.8, show.legend = FALSE) +
        ggplot2::scale_colour_manual(values = cores_m) +
        ggplot2::scale_linetype_manual(values = tipos_m) +
        ggplot2::coord_cartesian(ylim = c(max(0, min_y), 1.01)) +
        ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
        ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
        ggplot2::labs(
          title = sprintf(
            tr("Probabilidade exata de cobertura (n = %d, nominal γ = %s)", "Exact coverage probability (n = %d, nominal γ = %s)"),
            c_pt$n, fmt_pct(c_pt$gama, 0)
          ),
          subtitle = sprintf(
            tr("Vertical tracejada em p = %s: Wald = %s vs. Wilson = %s", "Dashed vertical at p = %s: Wald = %s vs. Wilson = %s"),
            fmt_num(c_pt$p_verd, 2), fmt_pct(c_pt$wald["cobertura"], 1), fmt_pct(c_pt$wilson["cobertura"], 1)
          ),
          x = tr("Proporção populacional verdadeira p", "True population proportion p"),
          y = tr("Probabilidade de cobertura", "Coverage probability"),
          caption = tr(
            "Pontilhada horizontal: nível nominal γ | Cobertura calculada por soma binomial exata em y = 0, …, n",
            "Dotted horizontal: nominal level γ | Coverage computed by exact binomial sum over y = 0, …, n"
          ),
          colour = NULL, linetype = NULL
        ) +
        tema_grafico(modo()) +
        ggplot2::theme(legend.position = "top", legend.justification = "left")
    }, alt = shiny::reactive({
      c_pt <- cob_ponto()
      sprintf(
        tr(
          "Curvas serrilhadas de cobertura exata para proporção com n = %d e nível %s; em p = %s, Wald cobre %s e Wilson cobre %s.",
          "Jagged exact coverage curves for a proportion with n = %d and level %s; at p = %s, Wald covers %s and Wilson covers %s."
        ),
        c_pt$n, fmt_pct(c_pt$gama, 0), fmt_num(c_pt$p_verd, 2),
        fmt_pct(c_pt$wald["cobertura"], 1), fmt_pct(c_pt$wilson["cobertura"], 1)
      )
    }))

    output$tabela_prop <- shiny::renderUI({
      c_pt <- cob_ponto()
      df <- data.frame(
        Metodo = c(
          "Wald",
          tr("Wilson (escore)", "Wilson (score)"),
          "Agresti-Coull (+2/+2)",
          "Clopper-Pearson"
        ),
        Cobertura = c(
          fmt_pct(c_pt$wald["cobertura"], 1),
          fmt_pct(c_pt$wilson["cobertura"], 1),
          fmt_pct(c_pt$agresti_coull["cobertura"], 1),
          fmt_pct(c_pt$clopper_pearson["cobertura"], 1)
        ),
        Largura = c(
          fmt_num(c_pt$wald["largura"], 3),
          fmt_num(c_pt$wilson["largura"], 3),
          fmt_num(c_pt$agresti_coull["largura"], 3),
          fmt_num(c_pt$clopper_pearson["largura"], 3)
        ),
        stringsAsFactors = FALSE
      )
      names(df) <- c(
        tr("Método", "Method"),
        tr("Cobertura exata", "Exact coverage"),
        tr("Largura esperada", "Expected width")
      )
      tabela_html(df, c("", "num", "num"))
    })

    output$titulo_amostra_obs <- shiny::renderText({
      am <- amostra_obs()
      sprintf(
        tr("Amostra observada: y = %d em n = %d (p̂ = %s, γ = %s)", "Observed sample: y = %d out of n = %d (p̂ = %s, γ = %s)"),
        am$y, am$n, fmt_num(am$phat, 3), fmt_pct(am$gama, 0)
      )
    })

    output$tabela_amostra_obs <- shiny::renderUI({
      am <- amostra_obs()
      df <- data.frame(
        Metodo = c(
          "Wald",
          tr("Wald conservador (1/4n)", "Conservative Wald (1/4n)"),
          tr("Wilson (escore)", "Wilson (score)"),
          "Agresti-Coull (+2/+2)",
          "Clopper-Pearson"
        ),
        IC = c(
          fmt_ic(am$wald[1], am$wald[2], 3),
          fmt_ic(am$wald_cons[1], am$wald_cons[2], 3),
          fmt_ic(am$wilson[1], am$wilson[2], 3),
          fmt_ic(am$agresti_coull[1], am$agresti_coull[2], 3),
          fmt_ic(am$clopper_pearson[1], am$clopper_pearson[2], 3)
        ),
        Largura = c(
          fmt_num(am$wald[2] - am$wald[1], 3),
          fmt_num(am$wald_cons[2] - am$wald_cons[1], 3),
          fmt_num(am$wilson[2] - am$wilson[1], 3),
          fmt_num(am$agresti_coull[2] - am$agresti_coull[1], 3),
          fmt_num(am$clopper_pearson[2] - am$clopper_pearson[1], 3)
        ),
        stringsAsFactors = FALSE
      )
      names(df) <- c(
        tr("Método", "Method"),
        sprintf(tr("IC %s", "%s CI"), fmt_pct(am$gama, 0)),
        tr("Largura", "Width")
      )
      tabela_html(df, c("", "num", "num"))
    })
  })
}
