# =============================================================================
# Script:  mod_erros_poder.R (Aba 2: Erros Tipo I, Tipo II e Poder)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-03
#
# Entrada:
#   - Modelo (média normal ou proporção), parâmetros sob H₀ e sob uma alternativa
#     pontual em H₁, tamanho amostral n, direção e nível α
# Saída:
#   - Curvas sobrepostas sob H₀ e sob H₁ com todas as caudas de α sombreadas,
#     região de erro tipo II (β) e poder (1 − β)
# =============================================================================

texto_erros_poder <- function() {
  tr(
    shiny::withMathJax(
      shiny::p(
        "Toda regra de decisão sobre \\(H_0\\) está sujeita a duas falhas assimétricas (Morettin e Bussab, seções 12.2,",
        "12.3 e 12.7, Quadros 12.1–12.4; Agresti e Finlay, seção 6.4, Tabela 6.5; Casella e Berger, seção 8.3.1, Tabela 8.3.1):",
        "o erro tipo I consiste em rejeitar \\(H_0\\) quando ela é verdadeira (probabilidade \\(\\alpha\\)), enquanto o",
        "erro tipo II consiste em não rejeitar \\(H_0\\) quando um valor alternativo em \\(H_1\\) é verdadeiro",
        "(probabilidade \\(\\beta\\)). O complementar \\(1 - \\beta\\) é o poder do teste naquele ponto alternativo —",
        "a probabilidade de detectar um efeito real existente."
      ),
      shiny::p(
        "Como na maioria dos problemas aplicados a alternativa é composta (por exemplo, \\(H_1: \\mu > \\mu_0\\) ou",
        "\\(H_1: \\mu \\neq \\mu_0\\)), a estratégia de Neyman e Pearson fixa primeiro \\(\\alpha\\) sob o valor nulo",
        "conhecido para determinar o(s) ponto(s) de corte da região crítica, e avalia \\(\\beta\\) em cada valor",
        "específico de interesse substancial (Morettin e Bussab, seção 12.7, Figura 12.8; Casella e Berger, Exemplos",
        "8.3.3 e 8.3.4). Morettin e Bussab (seção 12.2, p. 333) mostram que, com \\(n\\) fixo, deslocar o ponto",
        "crítico para reduzir \\(\\alpha\\) aumenta \\(\\beta\\), e Agresti e Finlay (seção 6.4, pp. 160–161) ilustram",
        "esse compromisso pelo julgamento criminal: com o mesmo conjunto de provas (\\(n\\) fixo), exigir evidência mais",
        "severa para não condenar um inocente (reduzir \\(\\alpha\\)) desloca o limiar crítico para a cauda e eleva a",
        "probabilidade de absolver um culpado (aumentar \\(\\beta\\)). A única maneira de reduzir \\(\\alpha\\) e",
        "\\(\\beta\\) ao mesmo tempo é ampliar \\(n\\), encolhendo os erros padrão das duas curvas."
      ),
      shiny::p(
        "Comparar os dois modelos desta aba revela um detalhe técnico destacado por Agresti e Finlay (seção 6.6,",
        "Exemplo 6.9, pp. 166–168). No teste \\(Z\\) para a média com \\(\\sigma\\) constante, a curva sob \\(H_1\\) é",
        "apenas uma translação rígida da curva sob \\(H_0\\) com o mesmo erro padrão \\(\\sigma/\\sqrt{n}\\). Na",
        "proporção, entretanto, a variância depende da própria probabilidade de sucesso: o corte crítico na etapa 1 usa",
        "\\(\\text{ep}_0 = \\sqrt{p_0(1 - p_0)/n}\\), mas a área de \\(\\beta\\) na etapa 2 precisa ser calculada com",
        "\\(\\text{ep}_1 = \\sqrt{p_1(1 - p_1)/n}\\), que muda o espalhamento da distribuição sob \\(H_1\\)."
      ),
      shiny::p(
        class = "mb-0",
        shiny::strong("Experimente:"),
        " selecione o Exemplo 6.9 de Agresti e Finlay (astrologia, \\(p_0 = 1/3\\), \\(n = 116\\), \\(\\alpha = 5\\%\\)):",
        "em \\(p_1 = 0{,}50\\), \\(\\beta = 2{,}1\\%\\) e o poder atinge \\(97{,}9\\%\\). Reduza \\(p_1\\) para",
        "\\(0{,}40\\) e veja \\(\\beta\\) saltar para \\(54{,}7\\%\\); depois volte a \\(p_1 = 0{,}50\\) e baixe",
        "\\(\\alpha\\) para \\(1\\%\\) para ver \\(\\beta\\) quadruplicar para \\(8{,}1\\%\\). Em seguida, troque",
        "para o teste bilateral e observe as duas caudas de \\(\\alpha/2\\) sombreadas sob \\(H_0\\)."
      )
    ),
    shiny::withMathJax(
      shiny::p(
        "Every decision rule regarding \\(H_0\\) faces two asymmetric errors (Morettin and Bussab, sections 12.2, 12.3",
        "and 12.7, Charts 12.1–12.4; Agresti and Finlay, section 6.4, Table 6.5; Casella and Berger, section 8.3.1, Table",
        "8.3.1): a type I error rejects \\(H_0\\) when it is true (probability \\(\\alpha\\)), whereas a type II error",
        "fails to reject \\(H_0\\) when a specific value in \\(H_1\\) holds (probability \\(\\beta\\)). Its complement",
        "\\(1 - \\beta\\) is the power of the test at that alternative — the probability of detecting a real effect."
      ),
      shiny::p(
        "Because applied alternatives are usually composite (such as \\(H_1: \\mu > \\mu_0\\) or \\(H_1: \\mu \\neq \\mu_0\\)),",
        "the Neyman-Pearson framework fixes \\(\\alpha\\) first under the known null value to set the critical cutoff(s),",
        "and then evaluates \\(\\beta\\) at substantively meaningful points (Morettin and Bussab, section 12.7, Figure",
        "12.8; Casella and Berger, Examples 8.3.3 and 8.3.4). Morettin and Bussab (section 12.2, p. 333) show that, with",
        "fixed \\(n\\), moving the cutoff to lower \\(\\alpha\\) raises \\(\\beta\\), and Agresti and Finlay (section 6.4,",
        "pp. 160–161) illustrate this trade-off through a criminal trial: for a fixed body of evidence",
        "(fixed \\(n\\)), demanding stronger proof so an innocent defendant is not convicted (lowering \\(\\alpha\\))",
        "pushes the cutoff into the tail and raises the probability of acquitting a guilty one (increasing \\(\\beta\\)).",
        "The only way to shrink both \\(\\alpha\\) and \\(\\beta\\) simultaneously is to increase \\(n\\), narrowing",
        "both sampling distributions."
      ),
      shiny::p(
        "Comparing the two models in this tab highlights a subtle point emphasized by Agresti and Finlay (section 6.6,",
        "Example 6.9, pp. 166–168). In the known-\\(\\sigma\\) normal mean test, the \\(H_1\\) curve is a pure location",
        "shift of the \\(H_0\\) curve with the same standard error \\(\\sigma/\\sqrt{n}\\). For a proportion, on the",
        "other hand, the variance depends on the parameter itself: step 1 finds the cutoff using",
        "\\(\\text{se}_0 = \\sqrt{p_0(1 - p_0)/n}\\), whereas step 2 integrates \\(\\beta\\) under",
        "\\(\\text{se}_1 = \\sqrt{p_1(1 - p_1)/n}\\), changing the spread of the alternative distribution."
      ),
      shiny::p(
        class = "mb-0",
        shiny::strong("Try it:"),
        " pick Agresti and Finlay's Example 6.9 (astrology, \\(p_0 = 1/3\\), \\(n = 116\\), \\(\\alpha = 5\\%\\)): at",
        "\\(p_1 = 0.50\\), \\(\\beta = 2.1\\%\\) and power reaches \\(97.9\\%\\). Lower \\(p_1\\) to \\(0.40\\) to watch",
        "\\(\\beta\\) jump to \\(54.7\\%\\); then restore \\(p_1 = 0.50\\) and cut \\(\\alpha\\) to \\(1\\%\\) to see",
        "\\(\\beta\\) quadruple to \\(8.1\\%\\). Finally, switch to the two-sided test to see both \\(\\alpha/2\\) tails",
        "shaded under \\(H_0\\)."
      )
    )
  )
}

cuidados_erros_poder <- function() {
  tr(
    list(
      "Não existe um único β" = paste(
        "enquanto α é fixado na fronteira nula, β varia continuamente conforme a distância entre o parâmetro verdadeiro",
        "e H₀: perto de H₀, β aproxima-se de 1 − α (Morettin e Bussab, seção 12.7, Tabela 12.1; Agresti e Finlay, seção 6.6, Figura 6.12, p. 168)."
      ),
      "Quem deve ocupar H₀ e H₁" = paste(
        "como fixar α controla apenas o erro tipo I, as hipóteses devem ser postas de modo que rejeitar H₀ indevidamente",
        "seja o erro mais grave; a hipótese de pesquisa, que exige evidência forte antes de ser afirmada, vai em H₁ (Casella",
        "e Berger, seção 8.3.1; Morettin e Bussab, seção 12.4, p. 339, e Problema 12.3, com o exemplo do júri)."
      ),
      "Custos distintos na teoria da decisão" = paste(
        "com custos c_I e c_II diferentes para os dois erros, Casella e Berger (seção 8.3.5, eq. 8.3.12 e Exemplo 8.3.31)",
        "mostram que o risco vale c_I vezes a probabilidade de erro tipo I sob H₀ (no máximo c_I · α) e c_II vezes a",
        "probabilidade de erro tipo II sob H₁ (lá escrito c_II(1 − β(θ)), porque o livro chama de β(θ) a função poder).",
        "Daí a escolha de α pesar os custos dos dois erros, em vez de seguir os 5% por hábito."
      ),
      "Não rejeição com poder baixo" = paste(
        "em amostras pequenas, falhar em rejeitar H₀ pode refletir apenas β elevado para efeitos relevantes (Wooldridge,",
        "Exemplo 4.7, p. 137); agências de fomento costumam exigir poder de ao menos 80% no efeito mínimo de interesse",
        "(Agresti e Finlay, seção 6.6, p. 169)."
      )
    ),
    list(
      "There is no single β" = paste(
        "whereas α is fixed at the null value, β varies continuously with the distance between the true parameter and",
        "H₀: close to H₀, β approaches 1 − α (Morettin and Bussab, section 12.7, Table 12.1; Agresti and Finlay, section 6.6, Figure 6.12, p. 168)."
      ),
      "Which claim belongs in H₀ vs. H₁" = paste(
        "since fixing α controls only type I error, hypotheses should be set so that wrongly rejecting H₀ is the costlier",
        "mistake; the research claim requiring strong evidence goes into H₁ (Casella and Berger, section 8.3.1; Morettin",
        "and Bussab, section 12.4, p. 339, and Problem 12.3, with the jury example)."
      ),
      "Asymmetric costs in decision theory" = paste(
        "under distinct error costs c_I and c_II, Casella and Berger (section 8.3.5, eq. 8.3.12 and Example 8.3.31) show",
        "that risk equals c_I times the type I error probability under H₀ (at most c_I · α) and c_II times the type II",
        "error probability under H₁ (written c_II(1 − β(θ)) there, since the book uses β(θ) for the power function).",
        "Hence α should weigh both error costs rather than default to 5% out of habit."
      ),
      "Non-rejection under low power" = paste(
        "in small samples, failing to reject H₀ may simply reflect large β at practically meaningful effects (Wooldridge,",
        "Example 4.7, p. 137); funding agencies typically require at least 80% power at the smallest effect of interest",
        "(Agresti and Finlay, section 6.6, p. 169)."
      )
    )
  )
}

mod_erros_poder_ui <- function(id) {
  ns <- shiny::NS(id)
  pr_lista <- presets_erros_poder()
  escolhas_pr <- stats::setNames(names(pr_lista), purrr::map_chr(pr_lista, "rotulo"))

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 335,
      shiny::selectInput(ns("preset_ep"), tr("Cenário dos livros", "Textbook scenario"), choices = escolhas_pr, selected = "padrao"),
      shiny::uiOutput(ns("nota_preset_ep")),
      shiny::radioButtons(
        ns("modelo_ep"),
        tr("Parâmetro analisado", "Target parameter"),
        choices = stats::setNames(
          c("media", "prop"),
          c(
            tr("Média μ (σ conhecido)", "Mean μ (known σ)"),
            tr("Proporção p ou π (ep₁ ≠ ep₀)", "Proportion p or π (se₁ ≠ se₀)")
          )
        ),
        selected = "media"
      ),
      shiny::radioButtons(
        ns("alt_ep"),
        tr("Hipótese alternativa H₁", "Alternative hypothesis H₁"),
        choices = stats::setNames(
          c("maior", "menor", "bilateral"),
          c(
            tr("> (à direita)", "> (right)"),
            tr("< (à esquerda)", "< (left)"),
            tr("≠ (bilateral)", "≠ (two-sided)")
          )
        ),
        selected = "maior",
        inline = TRUE
      ),
      shiny::conditionalPanel(
        condition = "input.modelo_ep == 'media'",
        ns = ns,
        bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::numericInput(ns("mu0_ep"), tr("Valor nulo μ₀", "Null value μ₀"), value = 50, step = 1),
          shiny::numericInput(ns("mu1_ep"), tr("Alternativa μ₁", "Alternative μ₁"), value = 52.5, step = 0.5)
        ),
        bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::numericInput(ns("sigma_ep"), tr("Desvio σ", "SD σ"), value = 6, min = 0.1, step = 0.5),
          shiny::numericInput(ns("n_ep"), tr("Amostra n", "Sample n"), value = 25, min = 2, max = 10000, step = 1)
        )
      ),
      shiny::conditionalPanel(
        condition = "input.modelo_ep == 'prop'",
        ns = ns,
        bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::numericInput(ns("p0_ep"), tr("Valor nulo p₀", "Null value p₀"), value = 0.3333, min = 0.01, max = 0.99, step = 0.01),
          shiny::numericInput(ns("p1_ep"), tr("Alternativa p₁", "Alternative p₁"), value = 0.50, min = 0.01, max = 0.99, step = 0.01)
        ),
        shiny::numericInput(ns("n_ep_p"), tr("Amostra n", "Sample n"), value = 116, min = 10, max = 10000, step = 1)
      ),
      shiny::sliderInput(ns("alpha_ep"), tr("Significância α (erro tipo I)", "Significance α (type I error)"), min = 0.01, max = 0.20, value = 0.05, step = 0.01)
    ),
    bslib::layout_columns(
      fill = FALSE,
      bslib::value_box(
        title = tr("Poder estatístico (1 − β)", "Statistical power (1 − β)"),
        value = shiny::textOutput(ns("vb_poder")),
        shiny::textOutput(ns("vb_poder_sub")),
        theme = "primary"
      ),
      bslib::value_box(
        title = tr("Erro tipo II (β)", "Type II error (β)"),
        value = shiny::textOutput(ns("vb_beta")),
        shiny::textOutput(ns("vb_beta_sub")),
        theme = "info"
      ),
      bslib::value_box(
        title = tr("Erro tipo I (α) e corte crítico", "Type I error (α) and critical cutoff"),
        value = shiny::textOutput(ns("vb_alfa_ep")),
        shiny::textOutput(ns("vb_alfa_ep_sub")),
        theme = NULL
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(shiny::textOutput(ns("titulo_grafico_ep"))),
        bslib::card_body(shiny::plotOutput(ns("grafico_ep"), height = "370px"))
      ),
      bslib::card(
        bslib::card_header(tr("Compromisso entre α, β, Poder e erros padrão", "Trade-off across α, β, Power and standard errors")),
        bslib::card_body(
          shiny::uiOutput(ns("tabela_ep")),
          shiny::hr(),
          shiny::uiOutput(ns("nota_direcao_ep"))
        )
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(texto_erros_poder())
      ),
      cartao_cuidados(tr("Cuidados", "Watch out"), cuidados_erros_poder())
    )
  )
}

mod_erros_poder_server <- function(id, modo = shiny::reactive("light")) {
  shiny::moduleServer(id, function(input, output, session) {
    aplicar_preset_ep <- function(chave) {
      pr_all <- presets_erros_poder()
      if (identical(chave, "livre") || is.null(pr_all[[chave]])) return(invisible(NULL))
      pr <- pr_all[[chave]]
      shiny::updateRadioButtons(session, "modelo_ep", selected = pr$modelo)
      shiny::updateRadioButtons(session, "alt_ep", selected = pr$alt)
      shiny::updateSliderInput(session, "alpha_ep", value = pr$alpha)
      shiny::updateNumericInput(session, "mu0_ep", value = pr$mu0)
      shiny::updateNumericInput(session, "mu1_ep", value = pr$mu1)
      shiny::updateNumericInput(session, "sigma_ep", value = pr$sigma)
      shiny::updateNumericInput(session, "n_ep", value = pr$n_media)
      shiny::updateNumericInput(session, "p0_ep", value = round(pr$p0, 4))
      shiny::updateNumericInput(session, "p1_ep", value = pr$p1)
      shiny::updateNumericInput(session, "n_ep_p", value = pr$n_prop)
    }

    shiny::observeEvent(input$preset_ep, ignoreInit = TRUE, {
      shiny::req(input$preset_ep)
      aplicar_preset_ep(input$preset_ep)
    })

    shiny::observeEvent(input$restaurar_preset_ep, {
      shiny::req(input$preset_ep)
      aplicar_preset_ep(input$preset_ep)
    })

    preset_ep_intacto <- function(pr) {
      base_ok <- identical(input$modelo_ep, pr$modelo) &&
        identical(input$alt_ep, pr$alt) &&
        isTRUE(abs(input$alpha_ep - pr$alpha) < 1e-6)
      if (!base_ok) return(FALSE)

      if (identical(pr$modelo, "media")) {
        isTRUE(abs(input$mu0_ep - pr$mu0) < 1e-6) &&
          isTRUE(abs(input$mu1_ep - pr$mu1) < 1e-6) &&
          isTRUE(abs(input$sigma_ep - pr$sigma) < 1e-6) &&
          isTRUE(input$n_ep == pr$n_media)
      } else {
        isTRUE(abs(input$p0_ep - round(pr$p0, 4)) < 1e-4) &&
          isTRUE(abs(input$p1_ep - pr$p1) < 1e-6) &&
          isTRUE(input$n_ep_p == pr$n_prop)
      }
    }

    output$nota_preset_ep <- shiny::renderUI({
      shiny::req(input$preset_ep)
      if (identical(input$preset_ep, "livre")) return(NULL)
      pr <- presets_erros_poder()[[input$preset_ep]]
      if (is.null(pr)) return(NULL)
      if (!preset_ep_intacto(pr)) {
        return(shiny::p(
          class = "small text-muted mb-2",
          tr("Parâmetros alterados em relação ao cenário. ", "Parameters changed from the textbook scenario. "),
          shiny::actionLink(session$ns("restaurar_preset_ep"), tr("Restaurar cenário", "Restore scenario"))
        ))
      }
      shiny::p(class = "small text-muted mb-2", pr$nota)
    })

    res <- shiny::reactive({
      shiny::req(input$modelo_ep, input$alt_ep, is.finite(input$alpha_ep))

      if (identical(input$modelo_ep, "media")) {
        shiny::validate(
          shiny::need(
            !is.null(input$mu0_ep) && is.finite(input$mu0_ep) &&
              !is.null(input$mu1_ep) && is.finite(input$mu1_ep),
            tr("Informe valores numéricos para μ₀ e μ₁.", "Enter numeric values for μ₀ and μ₁.")
          ),
          shiny::need(
            !is.null(input$sigma_ep) && is.finite(input$sigma_ep) && input$sigma_ep > 0,
            tr("Informe um desvio padrão σ maior que zero.", "Enter a standard deviation σ greater than zero.")
          ),
          shiny::need(
            !is.null(input$n_ep) && is.finite(input$n_ep) && input$n_ep >= 2,
            tr("Informe um tamanho amostral n ≥ 2.", "Enter a sample size n ≥ 2.")
          )
        )
        return(calcular_erros_poder(
          modelo = "media", theta0 = input$mu0_ep, theta1 = input$mu1_ep,
          sigma = input$sigma_ep, n = input$n_ep, alpha = input$alpha_ep, alt = input$alt_ep
        ))
      }

      shiny::validate(
        shiny::need(
          !is.null(input$p0_ep) && is.finite(input$p0_ep) && input$p0_ep > 0 && input$p0_ep < 1 &&
            !is.null(input$p1_ep) && is.finite(input$p1_ep) && input$p1_ep > 0 && input$p1_ep < 1,
          tr("Informe p₀ e p₁ estritamente entre 0 e 1.", "Enter p₀ and p₁ strictly between 0 and 1.")
        ),
        shiny::need(
          !is.null(input$n_ep_p) && is.finite(input$n_ep_p) && input$n_ep_p >= 10,
          tr("Informe um tamanho amostral n ≥ 10.", "Enter a sample size n ≥ 10.")
        )
      )
      calcular_erros_poder(
        modelo = "prop", theta0 = input$p0_ep, theta1 = input$p1_ep,
        n = input$n_ep_p, alpha = input$alpha_ep, alt = input$alt_ep
      )
    })

    fmt_corte_ep <- function(r) {
      dig <- if (identical(r$modelo, "prop")) 4 else 3
      if (is.finite(r$xc_inf) && is.finite(r$xc_sup)) {
        sprintf("%s | %s", fmt_num(r$xc_inf, dig), fmt_num(r$xc_sup, dig))
      } else if (is.finite(r$xc_sup)) {
        sprintf("≥ %s", fmt_num(r$xc_sup, dig))
      } else {
        sprintf("≤ %s", fmt_num(r$xc_inf, dig))
      }
    }

    output$vb_poder <- shiny::renderText(fmt_pct(res()$poder, 1))
    output$vb_poder_sub <- shiny::renderText({
      r <- res()
      if (!r$em_h1) {
        tr("Atenção: o valor alternativo escolhido não pertence a H₁", "Note: chosen alternative value does not lie in H₁")
      } else if (r$poder >= 0.80) {
        tr("Meta usual ≥ 80% atendida neste ponto", "Conventional ≥ 80% benchmark met at this point")
      } else {
        tr("Abaixo da meta usual de 80% (aumente n)", "Below the conventional 80% benchmark (increase n)")
      }
    })

    output$vb_beta <- shiny::renderText(fmt_pct(res()$beta, 1))
    output$vb_beta_sub <- shiny::renderText({
      r <- res()
      if (identical(r$modelo, "prop")) {
        sprintf("ep₀ = %s | ep₁ = %s", fmt_num(r$ep0, 4), fmt_num(r$ep1, 4))
      } else {
        sprintf("ep = σ/√n = %s", fmt_num(r$ep0, 3))
      }
    })

    output$vb_alfa_ep <- shiny::renderText(fmt_pct(res()$alpha, 1))
    output$vb_alfa_ep_sub <- shiny::renderText({
      sprintf(tr("RC: %s", "CR: %s"), fmt_corte_ep(res()))
    })

    output$titulo_grafico_ep <- shiny::renderText({
      if (identical(res()$modelo, "prop")) {
        tr("Distribuições amostrais de p̂ sob H₀ e sob H₁", "Sampling distributions of p̂ under H₀ and under H₁")
      } else {
        tr("Distribuições amostrais de X̄ sob H₀ e sob H₁", "Sampling distributions of X̄ under H₀ and under H₁")
      }
    })

    output$grafico_ep <- shiny::renderPlot({
      r <- res()
      pal <- paleta_modo(modo())

      x_min <- min(r$theta0 - 3.8 * r$ep0, r$theta1 - 3.8 * r$ep1)
      x_max <- max(r$theta0 + 3.8 * r$ep0, r$theta1 + 3.8 * r$ep1)
      xs <- seq(x_min, x_max, length.out = 500L)

      df <- data.frame(
        x = xs,
        h0 = stats::dnorm(xs, mean = r$theta0, sd = r$ep0),
        h1 = stats::dnorm(xs, mean = r$theta1, sd = r$ep1)
      )

      df_beta <- df[df$x >= r$xc_inf & df$x <= r$xc_sup, , drop = FALSE]

      g <- ggplot2::ggplot(df, ggplot2::aes(x = x)) +
        ggplot2::geom_area(data = df_beta, ggplot2::aes(y = h1), fill = pal$destaque, alpha = 0.25)

      if (is.finite(r$xc_inf)) {
        df_alfa_esq <- df[df$x <= r$xc_inf, , drop = FALSE]
        if (nrow(df_alfa_esq) > 1L) {
          g <- g +
            ggplot2::geom_area(data = df_alfa_esq, ggplot2::aes(y = h0), fill = pal$referencia, alpha = 0.38) +
            ggplot2::geom_vline(xintercept = r$xc_inf, colour = pal$referencia, linewidth = 0.9)
        }
      }
      if (is.finite(r$xc_sup)) {
        df_alfa_dir <- df[df$x >= r$xc_sup, , drop = FALSE]
        if (nrow(df_alfa_dir) > 1L) {
          g <- g +
            ggplot2::geom_area(data = df_alfa_dir, ggplot2::aes(y = h0), fill = pal$referencia, alpha = 0.38) +
            ggplot2::geom_vline(xintercept = r$xc_sup, colour = pal$referencia, linewidth = 0.9)
        }
      }

      rot_eixo_x <- if (identical(r$modelo, "prop")) expression(hat(p)) else expression(bar(X))
      dig_par <- if (identical(r$modelo, "prop")) 3 else 2

      g +
        ggplot2::geom_line(ggplot2::aes(y = h0), colour = pal$secundario, linewidth = 0.95, linetype = "dashed") +
        ggplot2::geom_line(ggplot2::aes(y = h1), colour = pal$destaque, linewidth = 1.05) +
        ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
        ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
        ggplot2::labs(
          title = sprintf(
            tr("Poder (1 − β) = %s | Erro tipo II (β) = %s", "Power (1 − β) = %s | Type II error (β) = %s"),
            fmt_pct(r$poder, 1), fmt_pct(r$beta, 1)
          ),
          subtitle = sprintf(
            tr("H0 centrada em %s vs. alternativa em %s (n = %d, α = %s)", "H0 centered at %s vs. alternative at %s (n = %d, α = %s)"),
            fmt_num(r$theta0, dig_par), fmt_num(r$theta1, dig_par), r$n, fmt_pct(r$alpha, 0)
          ),
          x = rot_eixo_x,
          y = tr("Densidade amostral", "Sampling density"),
          caption = com_cores(
            tr(
              "Tracejada: H0 | Sólida {destaque_f}: H1 | Área {referencia_f}: α | Área {destaque_f}: β",
              "Dashed: H0 | Solid {destaque}: H1 | {Referencia} area: α | {Destaque} area: β"
            ),
            modo()
          )
        ) +
        tema_grafico(modo())
    }, alt = shiny::reactive({
      r <- res()
      sprintf(
        tr(
          "Curvas amostrais sob H0 e H1 com n = %d, erro tipo I %s, erro tipo II %s e poder %s.",
          "Sampling curves under H0 and H1 with n = %d, type I error %s, type II error %s and power %s."
        ),
        r$n, fmt_pct(r$alpha, 1), fmt_pct(r$beta, 1), fmt_pct(r$poder, 1)
      )
    }))

    output$tabela_ep <- shiny::renderUI({
      r <- res()
      itens <- c(
        tr("Erro tipo I: α = P(rejeitar H₀ | H₀)", "Type I error: α = P(reject H₀ | H₀)"),
        tr("Não rejeição sob H₀: 1 − α", "Non-rejection under H₀: 1 − α"),
        tr("Erro tipo II: β = P(não rejeitar H₀ | θ₁)", "Type II error: β = P(do not reject H₀ | θ₁)"),
        tr("Poder: 1 − β = P(rejeitar H₀ | θ₁)", "Power: 1 − β = P(reject H₀ | θ₁)"),
        tr("Erro padrão sob H₀ (ep₀)", "Standard error under H₀ (se₀)"),
        if (identical(r$modelo, "prop")) tr("Erro padrão sob H₁ (ep₁)", "Standard error under H₁ (se₁)"),
        tr("Região crítica na escala amostral", "Critical region on estimator scale"),
        tr("Deslocamento padronizado (θ₁ − θ₀) / ep₀", "Standardized shift (θ₁ − θ₀) / se₀")
      )
      vals <- c(
        fmt_pct(r$alpha, 1),
        fmt_pct(1 - r$alpha, 1),
        fmt_pct(r$beta, 1),
        fmt_pct(r$poder, 1),
        fmt_num(r$ep0, 4),
        if (identical(r$modelo, "prop")) fmt_num(r$ep1, 4),
        fmt_corte_ep(r),
        fmt_num(r$dist_ep0, 2)
      )
      df <- data.frame(Quantidade = itens, Valor = vals, stringsAsFactors = FALSE)
      names(df) <- c(tr("Quantidade", "Quantity"), tr("Valor", "Value"))
      tabela_html(df, c("", "num"))
    })

    output$nota_direcao_ep <- shiny::renderUI({
      r <- res()
      if (!r$em_h1) {
        return(shiny::p(
          class = "mb-0 text-danger small",
          tr(
            "O valor alternativo escolhido não cai na direção de H₁: quando θ₁ pertence ao espaço nulo Θ₀, a probabilidade de rejeitar H₀ fica em α ou abaixo (Casella e Berger, Exemplo 8.3.10).",
            "The chosen alternative value does not fall in the direction of H₁: whenever θ₁ lies in the null region Θ₀, the rejection probability stays at or below α (Casella and Berger, Example 8.3.10)."
          )
        ))
      }
      shiny::p(
        class = "mb-0 small text-muted",
        tr(
          "Com n fixo, reduzir α desloca a linha crítica para a cauda e eleva β; para diminuir α e β simultaneamente, aumente n.",
          "With fixed n, lowering α pushes the critical cutoff into the tail and raises β; to reduce both α and β simultaneously, increase n."
        )
      )
    })
  })
}
