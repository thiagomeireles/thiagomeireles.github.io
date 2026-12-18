# =============================================================================
# Script:  mod_proporcoes_2.R (Aba 3: Duas proporções)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-07
#
# Entrada:
#   - Preset dos livros, desenho (independente k₁/n₁ e k₂/n₂ vs. tabela 2×2 de
#     pares para McNemar), alternativa H₁ e nível α
# Saída:
#   - Value boxes, gráfico comparativo (com linha de p̂ combinado ou divisão dos
#     pares discordantes), tabela com Z, Fisher exato, IC de Wald, IC ajustado
#     (+1/+1), risco relativo/OR ou McNemar, e cartões Entenda e Cuidados
# =============================================================================

texto_proporcoes_2 <- function() {
  tr(
    shiny::withMathJax(
      shiny::p(
        "Comparar uma resposta binária entre dois grupos independentes equivale a comparar duas probabilidades",
        "condicionais \\(p_1\\) e \\(p_2\\) nas linhas de uma tabela de contingência \\(2 \\times 2\\) (Agresti e Finlay,",
        "seção 7.2, pp. 190–191). Ao contrário do caso das médias, o erro padrão muda conforme o objetivo: o intervalo",
        "de confiança de Wald estima as variâncias separadamente, \\(\\text{ep} = \\sqrt{\\hat{p}_1(1 - \\hat{p}_1)/n_1 + \\hat{p}_2(1 - \\hat{p}_2)/n_2}\\)",
        "(Morettin e Bussab, eq. 13.35, p. 387; válido com pelo menos 10 sucessos e 10 fracassos em cada grupo), ao passo que o teste de \\(H_0: p_1 = p_2\\)",
        "impõe um valor comum estimado por \\(\\hat{p} = (k_1 + k_2)/(n_1 + n_2)\\) e usa \\(\\text{ep}_0 = \\sqrt{\\hat{p}(1 - \\hat{p})(1/n_1 + 1/n_2)}\\)",
        "em \\(Z = (\\hat{p}_1 - \\hat{p}_2)/\\text{ep}_0\\) (seção 13.5, eq. 13.36, p. 388),",
        "cujo quadrado coincide com o qui-quadrado de Pearson sem correção de continuidade (Agresti e Finlay, seção 8.3,",
        "p. 231)."
      ),
      shiny::p(
        "Quando alguma célula tem menos de 5 observações esperadas ou observadas, a aproximação normal perde validade.",
        "Condicionando na soma suficiente sob \\(H_0\\), \\(S = K_1 + K_2 = s\\), Casella e Berger (seção 8.3.4,",
        "Exemplo 8.3.30, com a derivação no Exercício 8.48) obtêm \\(K_1 \\mid S = s \\sim \\text{Hipergeométrica}(n_1 + n_2,\\,n_1,\\,s)\\),",
        "originando o teste exato de Fisher; para o intervalo em amostras pequenas, Agresti e Caffo (2000) e Agresti e",
        "Finlay (seção 7.6, pp. 204–205) somam um sucesso e um fracasso a cada amostra (\\(\\tilde{p}_i = (k_i + 1)/(n_i + 2)\\)).",
        "Além disso, quando \\(p_1\\) e \\(p_2\\) estão muito perto de zero, a diferença absoluta esconde efeitos",
        "substantivos que aparecem com clareza no risco relativo \\(\\hat{p}_1/\\hat{p}_2\\) ou na razão de chances",
        "(risco relativo: Agresti e Finlay, seção 7.1, p. 186; razão de chances: seção 8.4, pp. 235–236, e Casella e",
        "Berger, Exemplo 5.5.19)."
      ),
      shiny::p(
        "Já em amostras dependentes — os mesmos \\(n\\) itens ou sujeitos classificados duas vezes numa tabela \\(2 \\times 2\\)",
        "de pares \\((n_{11}, n_{12}, n_{21}, n_{22})\\) —, as células concordantes \\(n_{11}\\) e \\(n_{22}\\) cancelam-se",
        "em \\(\\hat{p}_1 - \\hat{p}_2 = (n_{12} - n_{21})/n\\). Sob \\(H_0: p_1 = p_2\\), cada par discordante tem",
        "probabilidade \\(1/2\\) de cair em \\((1, 2)\\) ou \\((2, 1)\\), resultando na estatística de McNemar",
        "\\(Z = (n_{12} - n_{21})/\\sqrt{n_{12} + n_{21}}\\) para \\(n_{12} + n_{21} > 20\\) (ou no teste binomial exato",
        "abaixo disso) e no erro padrão \\(\\text{ep} = n^{-1}\\sqrt{(n_{12} + n_{21}) - (n_{12} - n_{21})^2/n}\\) para o",
        "intervalo de confiança (Agresti e Finlay, seção 7.6, pp. 201–203)."
      ),
      shiny::p(
        class = "mb-0",
        shiny::strong("Experimente:"),
        " abra o Exemplo 7.9 (HIV e tentativa de suicídio, \\(10/28\\) vs. \\(1/23\\)) para ver a assimetria da",
        "hipergeométrica (Fisher unilateral \\(0{,}0068\\) vs. bilateral \\(0{,}0075\\)) e o recuo do intervalo ajustado;",
        "em seguida, selecione o Exemplo 7.8 (reconhecimento de fala) para inspecionar os \\(74\\) pares discordantes no",
        "teste de McNemar."
      )
    ),
    shiny::withMathJax(
      shiny::p(
        "Comparing a binary outcome across two independent groups amounts to comparing two conditional probabilities",
        "\\(p_1\\) and \\(p_2\\) across the rows of a \\(2 \\times 2\\) contingency table (Agresti and Finlay, section 7.2,",
        "pp. 190–191). Unlike the two-mean case, the standard error changes between estimation and testing: the Wald",
        "confidence interval estimates separate variances, \\(\\text{se} = \\sqrt{\\hat{p}_1(1 - \\hat{p}_1)/n_1 + \\hat{p}_2(1 - \\hat{p}_2)/n_2}\\)",
        "(Morettin and Bussab, eq. 13.35, p. 387; valid with at least 10 successes and 10 failures per group), whereas testing \\(H_0: p_1 = p_2\\) pools both",
        "samples into \\(\\hat{p} = (k_1 + k_2)/(n_1 + n_2)\\) and uses \\(\\text{se}_0 = \\sqrt{\\hat{p}(1 - \\hat{p})(1/n_1 + 1/n_2)}\\)",
        "in \\(Z = (\\hat{p}_1 - \\hat{p}_2)/\\text{se}_0\\) (section 13.5, eq. 13.36,",
        "p. 388), whose square matches Pearson's chi-squared statistic without continuity correction (Agresti and",
        "Finlay, section 8.3, p. 231)."
      ),
      shiny::p(
        "Whenever a cell count drops below 5, the normal approximation breaks down. Conditioning on the null sufficient",
        "statistic \\(S = K_1 + K_2 = s\\), Casella and Berger (section 8.3.4, Example 8.3.30, derived in Exercise 8.48) obtain",
        "\\(K_1 \\mid S = s \\sim \\text{Hypergeometric}(n_1 + n_2,\\,n_1,\\,s)\\), yielding Fisher's exact test; for",
        "small-sample interval estimation, Agresti and Caffo (2000) and Agresti and Finlay (section 7.6, pp. 204–205) add",
        "one success and one failure to each group (\\(\\tilde{p}_i = (k_i + 1)/(n_i + 2)\\)). Moreover, when both",
        "\\(p_1\\) and \\(p_2\\) lie near zero, the raw difference masks large multiplicative effects captured by the",
        "relative risk \\(\\hat{p}_1/\\hat{p}_2\\) or odds ratio (relative risk: Agresti and Finlay, section 7.1, p. 186; odds ratio: section 8.4,",
        "pp. 235–236, and Casella and Berger, Example 5.5.19)."
      ),
      shiny::p(
        "In dependent samples — the same \\(n\\) items or subjects classified twice in a \\(2 \\times 2\\) matched-pairs",
        "table \\((n_{11}, n_{12}, n_{21}, n_{22})\\) —, concordant cells \\(n_{11}\\) and \\(n_{22}\\) cancel out of",
        "\\(\\hat{p}_1 - \\hat{p}_2 = (n_{12} - n_{21})/n\\). Under \\(H_0: p_1 = p_2\\), each discordant pair falls into",
        "\\((1, 2)\\) or \\((2, 1)\\) with probability \\(1/2\\), producing McNemar's \\(Z = (n_{12} - n_{21})/\\sqrt{n_{12} + n_{21}}\\)",
        "when \\(n_{12} + n_{21} > 20\\) (or an exact binomial test below that) alongside the dependent CI standard error",
        "\\(\\text{se} = n^{-1}\\sqrt{(n_{12} + n_{21}) - (n_{12} - n_{21})^2/n}\\) (Agresti and Finlay, section 7.6, pp. 201–203)."
      ),
      shiny::p(
        class = "mb-0",
        shiny::strong("Try it:"),
        " select Example 7.9 (HIV and suicide attempt, \\(10/28\\) vs. \\(1/23\\)) to inspect the asymmetric",
        "hypergeometric p-values (one-sided \\(0.0068\\) vs. two-sided \\(0.0075\\)) and the adjusted CI shrinkage; next,",
        "open Example 7.8 (speech recognition) to examine the \\(74\\) discordant pairs in McNemar's test."
      )
    )
  )
}

cuidados_proporcoes_2 <- function() {
  tr(
    list(
      "Dois erros padrão distintos (teste vs. intervalo)" = paste(
        "em rara divergência perto da fronteira α, o teste Z bilateral com ep₀ combinado e o IC de Wald com ep separado",
        "podem discordar levemente, porque apenas o teste impõe p₁ = p₂ na variância (Agresti e Finlay, seção 7.2, pp. 188–190)."
      ),
      "Correção de continuidade no R vs. livros-texto" = paste(
        "stats::prop.test() e stats::mcnemar.test() aplicam correção de continuidade de Yates por padrão; para reproduzir",
        "o Z da eq. 13.36 de Morettin e Bussab (seção 13.5, p. 388), o Z² = χ² de Agresti e Finlay (seção 8.3, p. 231) e o z de McNemar (seção 7.6, p. 202),",
        "é preciso correct = FALSE."
      ),
      "Fisher bilateral não é o dobro do unilateral" = paste(
        "a distribuição hipergeométrica sob H₀ em geral é assimétrica (salvo casos especiais, como n₁ = n₂); stats::fisher.test() soma todas as tabelas",
        "com probabilidade menor ou igual à observada (0,0075 no Exemplo 7.9, e não 2 × 0,0068 = 0,0136; seção 7.6, p. 204)."
      ),
      "Modelo de Probabilidade Linear e heterocedasticidade" = shiny::tagList(
        "regredir Y ∈ {0, 1} numa variável ", shiny::em("dummy"), " reproduz p̂₁ − p̂₂, mas Var(Y | D) = p(D)[1 − p(D)] varia entre os grupos sempre ",
        "que p₁ ≠ p₂; os erros-padrão usuais de MQO deixam de ser válidos em geral e devem ser trocados pelos robustos à ",
        "heterocedasticidade (Wooldridge, seção 7.5, eq. 7.30, pp. 251–252; seções 8.2 e 8.5)."
      )
    ),
    list(
      "Two distinct standard errors (test vs. CI)" = paste(
        "near the α boundary, the two-sided Z test using pooled se₀ and the Wald CI using unpooled se can occasionally",
        "disagree slightly, because only the test enforces p₁ = p₂ inside the variance (Agresti and Finlay, section 7.2, pp. 188–190)."
      ),
      "Continuity correction in R vs. textbooks" = paste(
        "stats::prop.test() and stats::mcnemar.test() apply Yates's continuity correction by default; reproducing",
        "Morettin and Bussab's eq. 13.36 Z (section 13.5, p. 388), Agresti and Finlay's Z² = χ² (section 8.3, p. 231) and McNemar's z (section 7.6, p. 202)",
        "requires correct = FALSE."
      ),
      "Two-sided Fisher p-value is not twice one-sided" = paste(
        "the null hypergeometric distribution is generally skewed (except in special cases such as n₁ = n₂); stats::fisher.test() sums all tables with",
        "probability ≤ the observed table (0.0075 in Example 7.9 rather than 2 × 0.0068 = 0.0136; section 7.6, p. 204)."
      ),
      "Linear Probability Model and heteroscedasticity" = paste(
        "regressing Y ∈ {0, 1} on a group dummy recovers p̂₁ − p̂₂, but Var(Y | D) = p(D)[1 − p(D)] differs across groups",
        "whenever p₁ ≠ p₂; the usual OLS standard errors are then not generally valid and should be replaced by",
        "heteroskedasticity-robust ones (Wooldridge, section 7.5, eq. 7.30, pp. 251–252; sections 8.2 and 8.5)."
      )
    )
  )
}

mod_proporcoes_2_ui <- function(id) {
  ns <- shiny::NS(id)
  pr_lista <- presets_proporcoes_2()
  escolhas_pr <- stats::setNames(names(pr_lista), purrr::map_chr(pr_lista, "rotulo"))

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 340,
      shiny::selectInput(ns("preset_p2"), tr("Exemplo dos livros", "Textbook example"), choices = escolhas_pr, selected = "af_7_1"),
      shiny::uiOutput(ns("nota_preset_p2")),
      shiny::radioButtons(
        ns("desenho_p2"),
        tr("Desenho amostral", "Sampling design"),
        choices = stats::setNames(
          c("indep", "mcnemar"),
          c(
            tr("Amostras independentes (k₁/n₁ e k₂/n₂)", "Independent samples (k₁/n₁ and k₂/n₂)"),
            tr("Pares dependentes 2 × 2 (McNemar)", "Dependent 2 × 2 pairs (McNemar)")
          )
        ),
        selected = "indep"
      ),
      shiny::radioButtons(
        ns("alt_p2"),
        tr("Alternativa H₁ (para p₁ − p₂)", "Alternative H₁ (for p₁ − p₂)"),
        choices = stats::setNames(
          c("bilateral", "maior", "menor"),
          c(tr("≠ 0", "≠ 0"), tr("> 0", "> 0"), tr("< 0", "< 0"))
        ),
        selected = "bilateral",
        inline = TRUE
      ),
      shiny::conditionalPanel(
        condition = "input.desenho_p2 == 'indep'",
        ns = ns,
        bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::numericInput(ns("k1_p"), tr("Sucessos k₁", "Successes k₁"), value = 304, min = 0, max = 20000000, step = 1),
          shiny::numericInput(ns("n1_p"), tr("Tamanho n₁", "Size n₁"), value = 597, min = 1, max = 20000000, step = 1)
        ),
        bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::numericInput(ns("k2_p"), tr("Sucessos k₂", "Successes k₂"), value = 315, min = 0, max = 20000000, step = 1),
          shiny::numericInput(ns("n2_p"), tr("Tamanho n₂", "Size n₂"), value = 604, min = 1, max = 20000000, step = 1)
        )
      ),
      shiny::conditionalPanel(
        condition = "input.desenho_p2 == 'mcnemar'",
        ns = ns,
        bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::numericInput(ns("n11_m"), tr("Ambos sim (n₁₁)", "Both yes (n₁₁)"), value = 1921, min = 0, max = 1000000, step = 1),
          shiny::numericInput(ns("n12_m"), tr("Só 1 sim (n₁₂)", "Only 1 yes (n₁₂)"), value = 58, min = 0, max = 1000000, step = 1)
        ),
        bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::numericInput(ns("n21_m"), tr("Só 2 sim (n₂₁)", "Only 2 yes (n₂₁)"), value = 16, min = 0, max = 1000000, step = 1),
          shiny::numericInput(ns("n22_m"), tr("Ambos não (n₂₂)", "Both no (n₂₂)"), value = 5, min = 0, max = 1000000, step = 1)
        )
      ),
      shiny::sliderInput(ns("alpha_p2"), tr("Nível de significância α", "Significance level α"), min = 0.01, max = 0.10, value = 0.05, step = 0.01)
    ),
    bslib::layout_columns(
      fill = FALSE,
      bslib::value_box(
        title = tr("Diferença estimada (p̂₁ − p̂₂)", "Estimated difference (p̂₁ − p̂₂)"),
        value = shiny::textOutput(ns("vb_dif_p2")),
        shiny::textOutput(ns("vb_dif_p2_sub")),
        theme = "primary"
      ),
      bslib::value_box(
        title = shiny::textOutput(ns("vb_stat_p2_titulo")),
        value = shiny::textOutput(ns("vb_stat_p2")),
        shiny::textOutput(ns("vb_stat_p2_sub")),
        theme = "info"
      ),
      bslib::value_box(
        title = shiny::textOutput(ns("vb_dec_p2_titulo")),
        value = shiny::textOutput(ns("vb_dec_p2")),
        shiny::textOutput(ns("vb_dec_p2_sub")),
        theme = NULL
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(6, 6)),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(shiny::textOutput(ns("titulo_graf_p2"))),
        bslib::card_body(shiny::plotOutput(ns("grafico_p2"), height = "360px"))
      ),
      bslib::card(
        bslib::card_header(shiny::textOutput(ns("titulo_tab_p2"))),
        bslib::card_body(
          shiny::uiOutput(ns("tabela_p2")),
          shiny::hr(),
          shiny::uiOutput(ns("leitura_p2"))
        )
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(texto_proporcoes_2())
      ),
      cartao_cuidados(tr("Cuidados", "Watch out"), cuidados_proporcoes_2())
    )
  )
}

mod_proporcoes_2_server <- function(id, modo = shiny::reactive("light")) {
  shiny::moduleServer(id, function(input, output, session) {
    aplicar_preset_p2 <- function(chave) {
      pr_all <- presets_proporcoes_2()
      if (identical(chave, "livre") || is.null(pr_all[[chave]])) return(invisible(NULL))
      pr <- pr_all[[chave]]
      shiny::updateRadioButtons(session, "desenho_p2", selected = pr$desenho)
      shiny::updateRadioButtons(session, "alt_p2", selected = pr$alt)
      shiny::updateSliderInput(session, "alpha_p2", value = pr$alpha)
      shiny::updateNumericInput(session, "k1_p", value = pr$k1)
      shiny::updateNumericInput(session, "n1_p", value = pr$n1)
      shiny::updateNumericInput(session, "k2_p", value = pr$k2)
      shiny::updateNumericInput(session, "n2_p", value = pr$n2)
      shiny::updateNumericInput(session, "n11_m", value = pr$n11)
      shiny::updateNumericInput(session, "n12_m", value = pr$n12)
      shiny::updateNumericInput(session, "n21_m", value = pr$n21)
      shiny::updateNumericInput(session, "n22_m", value = pr$n22)
    }

    shiny::observeEvent(input$preset_p2, ignoreInit = TRUE, {
      shiny::req(input$preset_p2)
      aplicar_preset_p2(input$preset_p2)
    })

    shiny::observeEvent(input$restaurar_preset_p2, {
      shiny::req(input$preset_p2)
      aplicar_preset_p2(input$preset_p2)
    })

    preset_p2_intacto <- function(pr) {
      base_ok <- identical(input$desenho_p2, pr$desenho) &&
        identical(input$alt_p2, pr$alt) &&
        isTRUE(abs(input$alpha_p2 - pr$alpha) < 1e-6)
      if (!base_ok) return(FALSE)
      if (identical(pr$desenho, "indep")) {
        isTRUE(input$k1_p == pr$k1) && isTRUE(input$n1_p == pr$n1) &&
          isTRUE(input$k2_p == pr$k2) && isTRUE(input$n2_p == pr$n2)
      } else {
        isTRUE(input$n11_m == pr$n11) && isTRUE(input$n12_m == pr$n12) &&
          isTRUE(input$n21_m == pr$n21) && isTRUE(input$n22_m == pr$n22)
      }
    }

    output$nota_preset_p2 <- shiny::renderUI({
      shiny::req(input$preset_p2)
      if (identical(input$preset_p2, "livre")) return(NULL)
      pr <- presets_proporcoes_2()[[input$preset_p2]]
      if (is.null(pr)) return(NULL)
      if (!preset_p2_intacto(pr)) {
        return(shiny::p(
          class = "small text-muted mb-2",
          tr("Parâmetros alterados em relação ao exemplo. ", "Parameters changed from the example. "),
          shiny::actionLink(session$ns("restaurar_preset_p2"), tr("Restaurar exemplo", "Restore example"))
        ))
      }
      shiny::p(class = "small text-muted mb-2", pr$nota)
    })

    res <- shiny::reactive({
      shiny::req(input$desenho_p2, input$alt_p2, is.finite(input$alpha_p2))

      if (identical(input$desenho_p2, "indep")) {
        shiny::validate(
          shiny::need(
            !is.null(input$n1_p) && is.finite(input$n1_p) && input$n1_p >= 1 &&
              !is.null(input$n2_p) && is.finite(input$n2_p) && input$n2_p >= 1,
            tr("Informe tamanhos amostrais n₁ ≥ 1 e n₂ ≥ 1.", "Enter sample sizes n₁ ≥ 1 and n₂ ≥ 1.")
          ),
          shiny::need(
            !is.null(input$k1_p) && is.finite(input$k1_p) && input$k1_p >= 0 && input$k1_p <= input$n1_p &&
              !is.null(input$k2_p) && is.finite(input$k2_p) && input$k2_p >= 0 && input$k2_p <= input$n2_p,
            tr("Informe sucessos k₁ ∈ [0, n₁] e k₂ ∈ [0, n₂].", "Enter successes k₁ ∈ [0, n₁] and k₂ ∈ [0, n₂].")
          )
        )
        return(calcular_duas_prop_indep(
          k1 = input$k1_p, n1 = input$n1_p,
          k2 = input$k2_p, n2 = input$n2_p,
          alt = input$alt_p2, alpha = input$alpha_p2
        ))
      }

      shiny::validate(
        shiny::need(
          !is.null(input$n11_m) && is.finite(input$n11_m) && input$n11_m >= 0 &&
            !is.null(input$n12_m) && is.finite(input$n12_m) && input$n12_m >= 0 &&
            !is.null(input$n21_m) && is.finite(input$n21_m) && input$n21_m >= 0 &&
            !is.null(input$n22_m) && is.finite(input$n22_m) && input$n22_m >= 0,
          tr("Informe contagens não negativas nas quatro células.", "Enter non-negative counts in all four cells.")
        ),
        shiny::need(
          (input$n11_m + input$n12_m + input$n21_m + input$n22_m) >= 1,
          tr("O total de pares n deve ser pelo menos 1.", "Total pairs n must be at least 1.")
        )
      )
      calcular_duas_prop_mcnemar(
        n11 = input$n11_m, n12 = input$n12_m,
        n21 = input$n21_m, n22 = input$n22_m,
        alt = input$alt_p2, alpha = input$alpha_p2
      )
    })

    dig_dif <- function(r) {
      if (max(r$p1, r$p2) < 0.005) 6 else 4
    }

    output$vb_dif_p2 <- shiny::renderText({
      r <- res()
      if (max(r$p1, r$p2) < 0.005) fmt_sinal(r$dif, 6) else fmt_pct(r$dif, 2)
    })

    output$vb_dif_p2_sub <- shiny::renderText({
      r <- res()
      if (identical(r$desenho, "indep")) {
        rr_txt <- if (is.finite(r$rr)) fmt_num(r$rr, 2) else "—"
        sprintf("p̂₁ = %s | p̂₂ = %s | RR = %s", fmt_num(r$p1, dig_dif(r)), fmt_num(r$p2, dig_dif(r)), rr_txt)
      } else {
        sprintf(
          tr("p̂₁ = %s | p̂₂ = %s | Discordantes = %s", "p̂₁ = %s | p̂₂ = %s | Discordant = %s"),
          fmt_num(r$p1, 4), fmt_num(r$p2, 4), fmt_num(r$m_disc, 0)
        )
      }
    })

    output$vb_stat_p2_titulo <- shiny::renderText({
      r <- res()
      if (identical(r$desenho, "indep")) {
        if (r$usa_fisher) tr("Teste exato de Fisher (célula < 5)", "Fisher's exact test (cell < 5)") else tr("Teste Z (p̂ combinado sob H₀)", "Z test (pooled p̂ under H₀)")
      } else if (r$usa_binom) {
        tr("McNemar exato (binomial, ≤ 20 discordantes)", "Exact McNemar (binomial, ≤ 20 discordant)")
      } else {
        tr("Teste de McNemar (discordantes)", "McNemar's test (discordant pairs)")
      }
    })

    # O valor ao lado de Z é sempre o valor-p normal; o exato (Fisher ou binomial) vai em destaque
    # quando é ele que decide, para não juntar a estatística de um teste ao valor-p de outro
    decide_exato <- function(r) {
      if (identical(r$desenho, "indep")) r$usa_fisher else r$usa_binom
    }

    output$vb_stat_p2 <- shiny::renderText({
      r <- res()
      if (decide_exato(r)) {
        rot <- if (identical(r$desenho, "indep")) "Fisher" else tr("Binomial", "Binomial")
        sprintf("%s: %s", rot, fmt_rot_p(r$valor_p_decisao, 4))
      } else {
        sprintf("Z = %s (%s)", fmt_num(r$z, 2), fmt_rot_p(r$valor_p_z, 4))
      }
    })

    output$vb_stat_p2_sub <- shiny::renderText({
      r <- res()
      if (decide_exato(r)) {
        sprintf(tr("Z = %s (normal: %s)", "Z = %s (normal: %s)"), fmt_num(r$z, 2), fmt_rot_p(r$valor_p_z, 4))
      } else if (identical(r$desenho, "indep")) {
        sprintf("p̂ = %s | Fisher: %s", fmt_num(r$p_comb, dig_dif(r)), fmt_valor_p(r$valor_p_fisher, 4))
      } else {
        sprintf(tr("χ² = %s | Binomial: %s", "χ² = %s | Binomial: %s"), fmt_num(r$qui2, 2), fmt_valor_p(r$valor_p_binom, 4))
      }
    })

    output$vb_dec_p2_titulo <- shiny::renderText({
      sprintf(tr("Decisão (α = %s)", "Decision (α = %s)"), fmt_pct(res()$alpha, 0))
    })

    output$vb_dec_p2 <- shiny::renderText({
      if (res()$rejeita) tr("Rejeitar H₀", "Reject H₀") else tr("Não rejeitar H₀", "Do not reject H₀")
    })

    output$vb_dec_p2_sub <- shiny::renderText({
      r <- res()
      d_ic <- if (max(r$p1, r$p2) < 0.005) 6 else 3
      if (identical(r$desenho, "indep")) {
        ic_ref <- if (r$regra_ic_10) r$ic else r$ic_aj
        rot_ic <- if (r$regra_ic_10) tr("IC Wald", "Wald CI") else tr("IC +1/+1", "+1/+1 CI")
        sprintf("%s %s: %s", rot_ic, fmt_pct(1 - r$alpha, 0), fmt_ic(ic_ref[1], ic_ref[2], d_ic))
      } else {
        sprintf(tr("IC pareado %s: %s", "Paired %s CI: %s"), fmt_pct(1 - r$alpha, 0), fmt_ic(r$ic[1], r$ic[2], 3))
      }
    })

    output$titulo_graf_p2 <- shiny::renderText({
      if (identical(res()$desenho, "indep")) {
        tr("Proporções amostrais e proporção combinada sob H₀", "Sample proportions and pooled proportion under H₀")
      } else {
        tr("Divisão dos pares discordantes frente a 50% sob H₀", "Discordant-pair split against 50% under H₀")
      }
    })

    output$titulo_tab_p2 <- shiny::renderText({
      if (identical(res()$desenho, "indep")) {
        tr("Teste Z, Fisher exato, ICs e razão de riscos", "Z test, Fisher exact, CIs and relative risk")
      } else {
        tr("Teste de McNemar, binomial exato e IC dependente", "McNemar's test, exact binomial and dependent CI")
      }
    })

    output$grafico_p2 <- shiny::renderPlot({
      r <- res()
      pal <- paleta_modo(modo())

      if (identical(r$desenho, "indep")) {
        rot <- c(
          sprintf(tr("Grupo 1 (%s/%s)", "Group 1 (%s/%s)"), fmt_num(r$k1, 0), fmt_num(r$n1, 0)),
          sprintf(tr("Grupo 2 (%s/%s)", "Group 2 (%s/%s)"), fmt_num(r$k2, 0), fmt_num(r$n2, 0))
        )
        z_ic <- stats::qnorm(1 - r$alpha / 2)
        ep1 <- sqrt(r$p1 * (1 - r$p1) / r$n1)
        ep2 <- sqrt(r$p2 * (1 - r$p2) / r$n2)
        df <- data.frame(
          grupo = factor(rot, levels = rot),
          prop = c(r$p1, r$p2),
          inf = pmax(0, c(r$p1 - z_ic * ep1, r$p2 - z_ic * ep2)),
          sup = pmin(1, c(r$p1 + z_ic * ep1, r$p2 + z_ic * ep2)),
          stringsAsFactors = FALSE
        )
        teto_y <- max(df$sup, r$p_comb, 0.0001) * 1.18
        dig_rot <- if (max(r$p1, r$p2) < 0.005) 4 else 1

        ggplot2::ggplot(df, ggplot2::aes(x = grupo, y = prop, fill = grupo)) +
          ggplot2::geom_col(width = 0.46, alpha = 0.86) +
          ggplot2::geom_errorbar(ggplot2::aes(ymin = inf, ymax = sup), width = 0.12, linewidth = 0.85, colour = pal$linha) +
          ggplot2::geom_hline(yintercept = r$p_comb, colour = pal$referencia, linetype = "dashed", linewidth = 0.95) +
          ggplot2::geom_text(
            ggplot2::aes(y = sup, label = fmt_pct(prop, dig_rot)),
            vjust = -0.5, colour = pal$texto, fontface = "bold", size = 4.1
          ) +
          ggplot2::scale_fill_manual(values = c(pal$destaque, pal$neutro)) +
          ggplot2::scale_y_continuous(limits = c(0, min(1.12, teto_y)), labels = rotulos_eixo()) +
          ggplot2::labs(
            title = sprintf(
              tr("Diferença = %s | RR = %s", "Difference = %s | RR = %s"),
              fmt_pct(r$dif, if (max(r$p1, r$p2) < 0.005) 4 else 2),
              if (is.finite(r$rr)) fmt_num(r$rr, 2) else "—"
            ),
            subtitle = if (r$usa_fisher) {
              sprintf(
                tr("Menor célula = %s (< 5): decisão por Fisher exato (%s)", "Smallest cell = %s (< 5): decision via Fisher exact (%s)"),
                fmt_num(r$min_cel, 0), fmt_rot_p(r$valor_p_fisher, 4)
              )
            } else {
              sprintf(
                tr("Z = %s (%s) | prop. combinada = %s", "Z = %s (%s) | pooled prop. = %s"),
                fmt_num(r$z, 2), fmt_rot_p(r$valor_p_z, 4), fmt_pct(r$p_comb, dig_rot)
              )
            },
            x = NULL,
            y = tr("Proporção amostral", "Sample proportion"),
            caption = com_cores(
              tr("Tracejado {referencia}: proporção combinada sob H0 | Hastes: IC individual", "{Referencia} dashed: pooled proportion under H0 | Bars: individual CI"),
              modo()
            )
          ) +
          tema_grafico(modo())
      } else {
        rot_disc <- c(
          tr("Só 1 acertou / sim (n₁₂)", "Only 1 yes (n₁₂)"),
          tr("Só 2 acertou / sim (n₂₁)", "Only 2 yes (n₂₁)")
        )
        props_d <- if (r$m_disc > 0) c(r$n12, r$n21) / r$m_disc else c(0.5, 0.5)
        df_d <- data.frame(
          celula = factor(rot_disc, levels = rot_disc),
          contagem = c(r$n12, r$n21),
          prop = props_d,
          stringsAsFactors = FALSE
        )

        ggplot2::ggplot(df_d, ggplot2::aes(x = celula, y = prop, fill = celula)) +
          ggplot2::geom_col(width = 0.46, alpha = 0.88) +
          ggplot2::geom_hline(yintercept = 0.5, colour = pal$referencia, linetype = "dashed", linewidth = 0.95) +
          ggplot2::geom_text(
            ggplot2::aes(label = sprintf("%s (%s)", fmt_num(contagem, 0), fmt_pct(prop, 1))),
            vjust = -0.5, colour = pal$texto, fontface = "bold", size = 4.1
          ) +
          ggplot2::scale_fill_manual(values = c(pal$destaque, pal$apoio)) +
          ggplot2::scale_y_continuous(limits = c(0, 1.12), labels = rotulos_eixo()) +
          ggplot2::labs(
            title = sprintf(
              tr("Diferença = %s (em n = %s)", "Difference = %s (out of n = %s)"),
              fmt_pct(r$dif, 2), fmt_num(r$n, 0)
            ),
            subtitle = sprintf(
              tr("%s pares discordantes | Z de McNemar = %s (%s)", "%s discordant pairs | McNemar Z = %s (%s)"),
              fmt_num(r$m_disc, 0), fmt_num(r$z, 2), fmt_rot_p(r$valor_p_decisao, 4)
            ),
            x = NULL,
            y = tr("Fração dos discordantes", "Share of discordant pairs"),
            caption = com_cores(
              tr("Tracejado {referencia}: divisão 50% / 50% esperada sob H0: p₁ = p₂", "{Referencia} dashed: 50% / 50% split expected under H0: p₁ = p₂"),
              modo()
            )
          ) +
          tema_grafico(modo())
      }
    }, alt = shiny::reactive({
      r <- res()
      sprintf(
        tr(
          "Comparação de duas proporções (%s) com diferença %s, estatística Z %s e valor-p da decisão %s.",
          "Two-proportion comparison (%s) with difference %s, Z statistic %s and decision p-value %s."
        ),
        if (identical(r$desenho, "indep")) tr("amostras independentes", "independent samples") else tr("pares dependentes", "dependent pairs"),
        fmt_pct(r$dif, 2), fmt_num(r$z, 2), fmt_valor_p(r$valor_p_decisao, 4)
      )
    }))

    output$tabela_p2 <- shiny::renderUI({
      r <- res()
      conf_txt <- fmt_pct(1 - r$alpha, 0)
      d_p <- dig_dif(r)
      d_ic <- if (max(r$p1, r$p2) < 0.005) 6 else 3

      if (identical(r$desenho, "indep")) {
        medidas <- c(
          "p̂₁ | p̂₂",
          tr("p̂ combinado (sob H₀)", "Pooled p̂ (under H₀)"),
          tr("ep₀ (teste) | ep (Wald)", "se₀ (test) | se (Wald)"),
          tr("Estatística Z (χ² = Z²)", "Z statistic (χ² = Z²)"),
          tr("Valor-p normal (Z)", "Normal p-value (Z)"),
          tr("Valor-p exato de Fisher", "Fisher's exact p-value"),
          sprintf(tr("IC %s de Wald (p₁ − p₂)", "%s Wald CI (p₁ − p₂)"), conf_txt),
          sprintf(tr("IC %s ajustado (+1/+1, ep = %s)", "%s adjusted CI (+1/+1, se = %s)"), conf_txt, fmt_num(r$ep_aj, d_ic)),
          tr("Risco relativo (p̂₁/p̂₂) | OR", "Relative risk (p̂₁/p̂₂) | OR")
        )
        valores <- c(
          sprintf("%s | %s", fmt_num(r$p1, d_p), fmt_num(r$p2, d_p)),
          fmt_num(r$p_comb, d_p),
          sprintf("%s | %s", fmt_num(r$ep_h0, d_p), fmt_num(r$ep_ic, d_p)),
          sprintf("%s (%s)", fmt_num(r$z, 3), fmt_num(r$qui2, 2)),
          fmt_valor_p(r$valor_p_z, 4),
          if (!identical(r$alt, "bilateral")) {
            sprintf("%s (%s: %s)", fmt_valor_p(r$valor_p_fisher, 4), tr("bilat.", "2-sid."), fmt_valor_p(r$valor_p_fisher_bi, 4))
          } else {
            fmt_valor_p(r$valor_p_fisher, 4)
          },
          fmt_ic(r$ic[1], r$ic[2], d_ic),
          fmt_ic(r$ic_aj[1], r$ic_aj[2], d_ic),
          sprintf(
            "%s | %s",
            if (is.finite(r$rr)) fmt_num(r$rr, 2) else "—",
            if (is.finite(r$or_est)) fmt_num(r$or_est, 2) else "—"
          )
        )
      } else {
        medidas <- c(
          "p̂₁ | p̂₂",
          tr("Diferença p̂₁ − p̂₂ = (n₁₂ − n₂₁)/n", "Difference p̂₁ − p̂₂ = (n₁₂ − n₂₁)/n"),
          tr("Pares discordantes (n₁₂ + n₂₁)", "Discordant pairs (n₁₂ + n₂₁)"),
          tr("Z de McNemar (χ² = Z²)", "McNemar's Z (χ² = Z²)"),
          tr("Valor-p normal (McNemar)", "Normal p-value (McNemar)"),
          tr("Valor-p binomial exato (discordantes)", "Exact binomial p-value (discordant)"),
          tr("Erro padrão dependente (ep)", "Dependent standard error (se)"),
          sprintf(tr("IC %s dependente (p₁ − p₂)", "%s dependent CI (p₁ − p₂)"), conf_txt)
        )
        valores <- c(
          sprintf("%s | %s", fmt_num(r$p1, 4), fmt_num(r$p2, 4)),
          fmt_sinal(r$dif, 4),
          sprintf("%s (%s vs. %s)", fmt_num(r$m_disc, 0), fmt_num(r$n12, 0), fmt_num(r$n21, 0)),
          sprintf("%s (%s)", fmt_num(r$z, 3), fmt_num(r$qui2, 2)),
          fmt_valor_p(r$valor_p_z, 4),
          fmt_valor_p(r$valor_p_binom, 4),
          fmt_num(r$ep_dep, 4),
          fmt_ic(r$ic[1], r$ic[2], 3)
        )
      }

      df <- data.frame(Medida = medidas, Valor = valores, stringsAsFactors = FALSE)
      names(df) <- c(tr("Medida", "Measure"), tr("Resultado", "Result"))
      tabela_html(df, c("", "num"))
    })

    output$leitura_p2 <- shiny::renderUI({
      r <- res()
      if (identical(r$desenho, "indep")) {
        regra_txt <- if (r$regra_ic_10) {
          tr("Todas as quatro células têm pelo menos 10 observações: teste Z e IC de Wald têm boa cobertura.", "All four cells have at least 10 observations: both the Z test and Wald CI behave well.")
        } else if (r$regra_z_5) {
          tr("Menor célula entre 5 e 9: o teste Z permanece aceitável, mas prefira o IC ajustado (+1/+1) ao de Wald.", "Smallest cell between 5 and 9: the Z test remains acceptable, but prefer the adjusted (+1/+1) CI over Wald.")
        } else {
          tr("Há célula com menos de 5 observações: a decisão segue o teste exato de Fisher e o IC recomendado é o ajustado (+1/+1).", "At least one cell has fewer than 5 observations: the decision follows Fisher's exact test and the adjusted (+1/+1) CI.")
        }
      } else {
        regra_txt <- if (r$usa_binom) {
          tr("Com 20 ou menos pares discordantes, a decisão usa o valor-p binomial exato sobre n₁₂ ~ Binomial(n₁₂ + n₂₁, 0,5).", "With 20 or fewer discordant pairs, the decision uses the exact binomial p-value on n₁₂ ~ Binomial(n₁₂ + n₂₁, 0.5).")
        } else {
          tr("Com mais de 20 pares discordantes, a aproximação normal de McNemar e o binomial exato praticamente coincidem.", "With more than 20 discordant pairs, McNemar's normal approximation and the exact binomial closely agree.")
        }
      }
      shiny::p(class = "mb-0 small", regra_txt)
    })
  })
}
