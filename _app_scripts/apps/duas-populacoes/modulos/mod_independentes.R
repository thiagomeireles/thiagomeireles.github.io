# =============================================================================
# Script:  mod_independentes.R (Aba 1: Amostras independentes)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-07
#
# Entrada:
#   - Preset dos livros, dados reais de anorexia (Agresti & Finlay Ex. 7.7),
#     resumos amostrais (x̄, s, n) ou simulação reutilizável com n₁, n₂, σ₁, σ₂
# Saída:
#   - Value boxes, box plots com pontos/médias (ou intervalos de confiança no
#     modo resumo), tabela comparando F, t combinado, t de Welch (gl de R e gl
#     arredondado de Morettin & Bussab) e Wilcoxon/Mann-Whitney, além de
#     cartões Entenda e Cuidados
# =============================================================================

texto_independentes <- function() {
  tr(
    shiny::withMathJax(
      shiny::p(
        "Quando duas amostras aleatórias são extraídas sem vínculo entre as unidades de um grupo e as do outro,",
        "a variabilidade da diferença de médias soma as variabilidades individuais: \\(\\text{ep}(\\bar{X}_1 - \\bar{X}_2) = \\sqrt{\\text{ep}_1^2 + \\text{ep}_2^2} = \\sqrt{S_1^2/n_1 + S_2^2/n_2}\\)",
        "(Agresti e Finlay, seção 7.1, pp. 185–186; Morettin e Bussab, seção 13.3.1). Sob populações normais com",
        "variâncias desconhecidas mas iguais (\\(\\sigma_1^2 = \\sigma_2^2\\)), combina-se a informação dos dois grupos",
        "em \\(S_p^2 = [(n_1 - 1)S_1^2 + (n_2 - 1)S_2^2]/(n_1 + n_2 - 2)\\), obtendo a estatística exata",
        "\\(T = (\\bar{X}_1 - \\bar{X}_2)/[S_p\\sqrt{1/n_1 + 1/n_2}] \\sim t_{n_1 + n_2 - 2}\\) — caso particular",
        "do contraste de dois tratamentos na ANOVA e da regressão simples sobre uma variável ", shiny::em("dummy"), " sob homocedasticidade",
        "(Casella e Berger, seção 11.2.3, eqs. 11.2.5–11.2.6 com k = 2 e Exemplo 11.2.6, e Exercício 8.41 para o teste de duas amostras; Wooldridge, seção 7.2, eq. 7.5, p. 231)."
      ),
      shiny::p(
        "Sem impor \\(\\sigma_1^2 = \\sigma_2^2\\) — o problema clássico de Behrens-Fisher (Casella e Berger, seção 11.2.1) —,",
        "o teste de Welch (1947) mantém as variâncias separadas no erro padrão e aproxima a distribuição nula por uma",
        "\\(t_\\nu\\) com graus de liberdade de Welch-Satterthwaite \\(\\nu = (A + B)^2/[A^2/(n_1 - 1) + B^2/(n_2 - 1)]\\),",
        "em que \\(A = S_1^2/n_1\\) e \\(B = S_2^2/n_2\\) (Morettin e Bussab, seção 13.3.1(b), eqs. 13.13–13.14, pp. 370–371; Agresti e Finlay,",
        "seção 7.3, p. 191, que nomeia a aproximação sem imprimir a fórmula; Casella e Berger, Exemplo 7.2.3). Morettin e Bussab arredondam \\(\\nu\\) para o inteiro mais próximo, ao passo que o R",
        "preserva \\(\\nu\\) fracionário (a saída do SPSS na Tabela 7.6 de Agresti e Finlay, p. 199, imprime 50 para ν = 50,97). Com \\(n_1 = n_2\\),",
        "as estatísticas \\(t\\) combinada e de Welch coincidem exatamente; quando \\(n_1 \\neq n_2\\) e o grupo menor",
        "é mais disperso, porém, \\(S_p\\) subestima o erro padrão e infla falsos positivos no teste combinado."
      ),
      shiny::p(
        "Quando as populações não são normais (como os histogramas assimétricos do Exemplo 13.9) ou a variável é ordinal,",
        "Morettin e Bussab (seção 13.3.2, pp. 372–381) e Agresti e Finlay (seção 7.7, pp. 205–206) recorrem ao teste de",
        "soma de postos de Wilcoxon, equivalente à estatística U de Mann-Whitney (eq. 13.22). Além do valor-p e do",
        "intervalo de confiança para o deslocamento,",
        "Agresti e Finlay complementam a comparação com duas medidas adimensionais de magnitude: o tamanho de efeito",
        "paramétrico \\(d = (\\bar{X}_1 - \\bar{X}_2)/S_p\\) (seção 7.5, p. 200) e a probabilidade estimada de superioridade",
        "\\(\\hat{P}(X_1 > X_2)\\) (seção 7.7, p. 206; empates contam 1/2; igual a \\(0{,}50\\) quando as duas distribuições são idênticas)."
      ),
      shiny::p(
        class = "mb-0",
        shiny::strong("Experimente:"),
        " compare o Exemplo 7.7 da anorexia (em que \\(s_1 \\approx s_2\\) deixa \\(t\\) combinado, Welch e Wilcoxon",
        "praticamente idênticos) com o preset Behrens-Fisher desbalanceado (\\(n_1 = 12, \\sigma_1 = 12\\) contra",
        "\\(n_2 = 48, \\sigma_2 = 3\\) sob \\(H_0\\)): repare como o erro padrão combinado cai para perto da metade do",
        "erro padrão de Welch."
      )
    ),
    shiny::withMathJax(
      shiny::p(
        "When two random samples are drawn with no pairing across units, the sampling variance of the mean difference",
        "adds the two group variances: \\(\\text{se}(\\bar{X}_1 - \\bar{X}_2) = \\sqrt{\\text{se}_1^2 + \\text{se}_2^2} = \\sqrt{S_1^2/n_1 + S_2^2/n_2}\\)",
        "(Agresti and Finlay, section 7.1, pp. 185–186; Morettin and Bussab, section 13.3.1). Under normal populations",
        "with unknown but equal variances (\\(\\sigma_1^2 = \\sigma_2^2\\)), pooling both sample variances into",
        "\\(S_p^2 = [(n_1 - 1)S_1^2 + (n_2 - 1)S_2^2]/(n_1 + n_2 - 2)\\) yields the exact statistic",
        "\\(T = (\\bar{X}_1 - \\bar{X}_2)/[S_p\\sqrt{1/n_1 + 1/n_2}] \\sim t_{n_1 + n_2 - 2}\\) — a two-group",
        "ANOVA contrast and an OLS regression on a binary dummy variable under homoscedasticity (Casella and Berger,",
        "section 11.2.3, eqs. 11.2.5–11.2.6 with k = 2 and Example 11.2.6, plus Exercise 8.41 for the two-sample test; Wooldridge, section 7.2, eq. 7.5, p. 231)."
      ),
      shiny::p(
        "Without assuming \\(\\sigma_1^2 = \\sigma_2^2\\) — the Behrens-Fisher problem (Casella and Berger, section 11.2.1) —,",
        "Welch's (1947) test keeps separate variances in the standard error and approximates the null distribution by",
        "\\(t_\\nu\\) with Welch-Satterthwaite degrees of freedom \\(\\nu = (A + B)^2/[A^2/(n_1 - 1) + B^2/(n_2 - 1)]\\),",
        "where \\(A = S_1^2/n_1\\) and \\(B = S_2^2/n_2\\) (Morettin and Bussab, section 13.3.1(b), eqs. 13.13–13.14, pp. 370–371; Agresti and",
        "Finlay, section 7.3, p. 191, which names the approximation without printing it; Casella and Berger, Example 7.2.3). Morettin and Bussab round \\(\\nu\\) to the nearest integer, whereas R keeps",
        "fractional \\(\\nu\\) (the SPSS output in Agresti and Finlay's Table 7.6, p. 199, prints 50 for ν = 50.97). Whenever \\(n_1 = n_2\\),",
        "the pooled and Welch \\(t\\) statistics are identical; when \\(n_1 \\neq n_2\\) and the smaller group has larger",
        "spread, however, \\(S_p\\) underestimates the standard error and inflates Type I error in the pooled test."
      ),
      shiny::p(
        "When populations are non-normal (such as the skewed histograms in Example 13.9) or the variable is ordinal,",
        "Morettin and Bussab (section 13.3.2, pp. 372–381) and Agresti and Finlay (section 7.7, pp. 205–206) turn to",
        "Wilcoxon's rank-sum test, equivalent to the Mann-Whitney U statistic (eq. 13.22). Alongside p-values and location-shift confidence intervals, Agresti and Finlay report two unit-free effect",
        "measures: the parametric effect size \\(d = (\\bar{X}_1 - \\bar{X}_2)/S_p\\) (section 7.5, p. 200) and the",
        "estimated probability of superiority \\(\\hat{P}(X_1 > X_2)\\) (section 7.7, p. 206; ties count 1/2; equal to \\(0.50\\) when both distributions are identical)."
      ),
      shiny::p(
        class = "mb-0",
        shiny::strong("Try it:"),
        " contrast Example 7.7 on anorexia (where \\(s_1 \\approx s_2\\) makes pooled \\(t\\), Welch and Wilcoxon nearly",
        "identical) against the unbalanced Behrens-Fisher preset (\\(n_1 = 12, \\sigma_1 = 12\\) vs.",
        "\\(n_2 = 48, \\sigma_2 = 3\\) under \\(H_0\\)): watch the pooled standard error drop to roughly half of Welch's."
      )
    )
  )
}

cuidados_independentes <- function() {
  tr(
    list(
      "Não escolha o teste t pelo teste F preliminar" = paste(
        "Morettin e Bussab (seções 13.1–13.3, pp. 364–371) recomendam o teste F preliminar (W = S₁²/S₂² ~ F(n₁ − 1, n₂ − 1),",
        "eq. 13.4) para escolher entre variâncias iguais e desiguais, mas esse teste pressupõe populações normais. Agresti e",
        "Finlay (seção 7.5, p. 200) desaconselham usá-lo como filtro prévio e indicam o t aproximado de Welch (seção 7.3)",
        "quando há indício de desvios muito diferentes, por exemplo um desvio padrão amostral pelo menos o dobro do outro. Morettin e Bussab notam ainda que o t é pouco sensível à",
        "heterogeneidade de variâncias quando n₁ = n₂ (seção 13.3.2, p. 381)."
      ),
      "Ordem da diferença e sinal do intervalo" = paste(
        "t.test(x, y) no R estima μ₁ − μ₂ (grupo 1 menos grupo 2), enquanto Agresti e Finlay alternam entre μ₂ − μ₁",
        "(Exemplos 7.3–7.4) e μ₁ − μ₂ (Exemplo 7.7); trocar a ordem apenas inverte o sinal da estimativa e dos extremos do IC",
        "(seção 7.3, p. 192)."
      ),
      "Variáveis ordinais com muitos empates" = shiny::tagList(
        "no Exemplo 7.10 de Agresti e Finlay (Tabela 7.9, pp. 207–208, consumo materno de álcool e malformação), o teste t com ",
        "escores nos pontos médios dá t = 2,56 (valor-p = 0,0104), enquanto o Wilcoxon com postos médios (", shiny::em("midranks"), ") dá ",
        "valor-p = 0,5533 porque comprime três categorias raras quase no mesmo posto; em escalas ordinais discretas, faça ",
        "estudo de sensibilidade dos escores."
      ),
      "Diferença de médias não implica efeito causal" = paste(
        "em cortes transversais observacionais (como a Tabela 7.1 de trabalho doméstico), rejeitar μ₁ = μ₂ documenta",
        "associação descritiva na população amostrada, ainda que não estabeleça efeito causal sem atribuição aleatória ou",
        "controle de confundidores (Agresti e Finlay, seções 2.2 e 7.1; Wooldridge, seção 7.6, eq. 7.34, pp. 253–255)."
      )
    ),
    list(
      "Do not pick the t test via a preliminary F test" = paste(
        "Morettin and Bussab (sections 13.1–13.3, pp. 364–371) recommend a preliminary F test (W = S₁²/S₂² ~",
        "F(n₁ − 1, n₂ − 1), eq. 13.4) to choose between the equal- and unequal-variance formulas, but that test assumes",
        "normal populations. Agresti and Finlay (section 7.5, p. 200) advise against using it as a gatekeeper and recommend",
        "Welch's approximate t (section 7.3) when the data suggest very different SDs, e.g. one sample SD at least double the other. Morettin and Bussab also note that t",
        "is little affected by unequal variances when n₁ = n₂ (section 13.3.2, p. 381)."
      ),
      "Order of subtraction and CI signs" = paste(
        "R's t.test(x, y) estimates μ₁ − μ₂ (group 1 minus group 2), whereas Agresti and Finlay alternate between μ₂ − μ₁",
        "(Examples 7.3–7.4) and μ₁ − μ₂ (Example 7.7); swapping group labels simply flips the sign of the estimate and",
        "both CI endpoints (section 7.3, p. 192)."
      ),
      "Ordinal variables with heavy ties" = paste(
        "in Agresti and Finlay's Example 7.10 (Table 7.9, pp. 207–208, maternal alcohol use and infant malformation), a t test",
        "on midpoint scores gives t = 2.56 (p-value = 0.0104), whereas Wilcoxon with midranks gives p-value = 0.5533",
        "because three sparse upper categories collapse onto nearly identical midranks; run a score sensitivity study on",
        "discrete ordinal scales."
      ),
      "A mean difference is not automatically causal" = paste(
        "in observational cross-sections (such as Table 7.1 on housework), rejecting μ₁ = μ₂ establishes a population",
        "association, although a causal effect cannot be claimed without random assignment or adjustment for confounders",
        "(Agresti and Finlay, sections 2.2 and 7.1; Wooldridge, section 7.6, eq. 7.34, pp. 253–255)."
      )
    )
  )
}

mod_independentes_ui <- function(id) {
  ns <- shiny::NS(id)
  pr_lista <- presets_independentes()
  escolhas_pr <- stats::setNames(names(pr_lista), purrr::map_chr(pr_lista, "rotulo"))

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 340,
      shiny::selectInput(ns("preset_ind"), tr("Exemplo ou cenário", "Example or scenario"), choices = escolhas_pr, selected = "af_7_7"),
      shiny::uiOutput(ns("nota_preset_ind")),
      shiny::radioButtons(
        ns("fonte_ind"),
        tr("Origem dos dados", "Data source"),
        choices = stats::setNames(
          c("anorexia", "resumo", "sim"),
          c(
            tr("Dados reais: anorexia (Ex. 7.7)", "Real data: anorexia (Ex. 7.7)"),
            tr("Resumos amostrais (x̄, s, n)", "Sample summaries (x̄, s, n)"),
            tr("Amostras simuladas", "Simulated samples")
          )
        ),
        selected = "anorexia"
      ),
      shiny::radioButtons(
        ns("alt_ind"),
        tr("Alternativa H₁ (para μ₁ − μ₂)", "Alternative H₁ (for μ₁ − μ₂)"),
        choices = stats::setNames(
          c("bilateral", "maior", "menor"),
          c(tr("≠ (bilateral)", "≠ (two-sided)"), tr("> 0", "> 0"), tr("< 0", "< 0"))
        ),
        selected = "bilateral",
        inline = TRUE
      ),
      shiny::conditionalPanel(
        condition = "input.fonte_ind == 'sim'",
        ns = ns,
        shiny::selectInput(
          ns("forma_ind"),
          tr("Forma populacional", "Population shape"),
          choices = stats::setNames(
            c("normal", "exponencial", "contaminada"),
            c(
              tr("Normal", "Normal"),
              tr("Exponencial deslocada (assimétrica)", "Shifted exponential (skewed)"),
              tr("Contaminada (10% outliers)", "Contaminated (10% outliers)")
            )
          ),
          selected = "normal"
        ),
        shiny::sliderInput(ns("diff_mu"), tr("Diferença real μ₁ − μ₂", "True difference μ₁ − μ₂"), min = -6, max = 8, value = 3, step = 0.5),
        bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::numericInput(ns("sd1"), tr("DP grupo 1 (σ₁)", "Group 1 SD (σ₁)"), value = 5, min = 0.5, max = 50, step = 0.5),
          shiny::numericInput(ns("sd2"), tr("DP grupo 2 (σ₂)", "Group 2 SD (σ₂)"), value = 5, min = 0.5, max = 50, step = 0.5)
        ),
        bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::numericInput(ns("n1_ind"), tr("Tamanho n₁", "Size n₁"), value = 25, min = 4, max = 120, step = 1),
          shiny::numericInput(ns("n2_ind"), tr("Tamanho n₂", "Size n₂"), value = 25, min = 4, max = 120, step = 1)
        ),
        shiny::actionButton(ns("sortear"), tr("Sortear novas amostras", "Draw new samples"), class = "btn-sm btn-primary mb-2")
      ),
      shiny::conditionalPanel(
        condition = "input.fonte_ind == 'resumo'",
        ns = ns,
        bslib::layout_columns(
          col_widths = c(4, 4, 4),
          shiny::numericInput(ns("m1_res"), "x̄₁", value = 37, step = 0.5),
          shiny::numericInput(ns("s1_res"), "s₁", value = 16, min = 0.01, step = 0.5),
          shiny::numericInput(ns("n1_res"), "n₁", value = 733, min = 2, max = 100000, step = 1)
        ),
        bslib::layout_columns(
          col_widths = c(4, 4, 4),
          shiny::numericInput(ns("m2_res"), "x̄₂", value = 23, step = 0.5),
          shiny::numericInput(ns("s2_res"), "s₂", value = 32, min = 0.01, step = 0.5),
          shiny::numericInput(ns("n2_res"), "n₂", value = 1219, min = 2, max = 100000, step = 1)
        )
      ),
      shiny::sliderInput(ns("alpha_ind"), tr("Nível de significância α", "Significance level α"), min = 0.01, max = 0.10, value = 0.05, step = 0.01)
    ),
    bslib::layout_columns(
      fill = FALSE,
      bslib::value_box(
        title = tr("Diferença amostral (x̄₁ − x̄₂)", "Sample difference (x̄₁ − x̄₂)"),
        value = shiny::textOutput(ns("vb_dif_ind")),
        shiny::textOutput(ns("vb_dif_ind_sub")),
        theme = "primary"
      ),
      bslib::value_box(
        title = shiny::textOutput(ns("vb_welch_titulo")),
        value = shiny::textOutput(ns("vb_welch_val")),
        shiny::textOutput(ns("vb_welch_sub")),
        theme = "info"
      ),
      bslib::value_box(
        title = shiny::textOutput(ns("vb_comp_titulo")),
        value = shiny::textOutput(ns("vb_comp_val")),
        shiny::textOutput(ns("vb_comp_sub")),
        theme = NULL
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(6, 6)),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(shiny::textOutput(ns("titulo_graf_ind"))),
        bslib::card_body(shiny::plotOutput(ns("grafico_ind"), height = "370px"))
      ),
      bslib::card(
        bslib::card_header(tr("Testes F, t combinado, t de Welch e Wilcoxon/Mann-Whitney", "F, pooled t, Welch's t and Wilcoxon/Mann-Whitney tests")),
        bslib::card_body(
          shiny::uiOutput(ns("tabela_ind")),
          shiny::hr(),
          shiny::uiOutput(ns("leitura_ind"))
        )
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(texto_independentes())
      ),
      cartao_cuidados(tr("Cuidados", "Watch out"), cuidados_independentes())
    )
  )
}

mod_independentes_server <- function(id, modo = shiny::reactive("light")) {
  shiny::moduleServer(id, function(input, output, session) {
    aplicar_preset_ind <- function(chave) {
      pr_all <- presets_independentes()
      if (identical(chave, "livre") || is.null(pr_all[[chave]])) return(invisible(NULL))
      pr <- pr_all[[chave]]
      shiny::updateRadioButtons(session, "fonte_ind", selected = pr$fonte)
      shiny::updateRadioButtons(session, "alt_ind", selected = pr$alt)
      shiny::updateSliderInput(session, "alpha_ind", value = pr$alpha)
      shiny::updateSelectInput(session, "forma_ind", selected = pr$forma)
      shiny::updateSliderInput(session, "diff_mu", value = pr$diff_mu)
      shiny::updateNumericInput(session, "sd1", value = pr$sd1)
      shiny::updateNumericInput(session, "sd2", value = pr$sd2)
      shiny::updateNumericInput(session, "n1_ind", value = pr$n1)
      shiny::updateNumericInput(session, "n2_ind", value = pr$n2)
      shiny::updateNumericInput(session, "m1_res", value = pr$m1_res)
      shiny::updateNumericInput(session, "s1_res", value = pr$s1_res)
      shiny::updateNumericInput(session, "n1_res", value = pr$n1_res)
      shiny::updateNumericInput(session, "m2_res", value = pr$m2_res)
      shiny::updateNumericInput(session, "s2_res", value = pr$s2_res)
      shiny::updateNumericInput(session, "n2_res", value = pr$n2_res)
    }

    shiny::observeEvent(input$preset_ind, ignoreInit = TRUE, {
      shiny::req(input$preset_ind)
      aplicar_preset_ind(input$preset_ind)
    })

    shiny::observeEvent(input$restaurar_preset_ind, {
      shiny::req(input$preset_ind)
      aplicar_preset_ind(input$preset_ind)
    })

    preset_ind_intacto <- function(pr) {
      base_ok <- identical(input$fonte_ind, pr$fonte) &&
        identical(input$alt_ind, pr$alt) &&
        isTRUE(abs(input$alpha_ind - pr$alpha) < 1e-6)
      if (!base_ok) return(FALSE)
      if (identical(pr$fonte, "anorexia")) return(TRUE)
      if (identical(pr$fonte, "resumo")) {
        return(
          isTRUE(abs(input$m1_res - pr$m1_res) < 1e-6) &&
            isTRUE(abs(input$s1_res - pr$s1_res) < 1e-6) &&
            isTRUE(input$n1_res == pr$n1_res) &&
            isTRUE(abs(input$m2_res - pr$m2_res) < 1e-6) &&
            isTRUE(abs(input$s2_res - pr$s2_res) < 1e-6) &&
            isTRUE(input$n2_res == pr$n2_res)
        )
      }
      identical(input$forma_ind, pr$forma) &&
        isTRUE(abs(input$diff_mu - pr$diff_mu) < 1e-6) &&
        isTRUE(abs(input$sd1 - pr$sd1) < 1e-6) &&
        isTRUE(abs(input$sd2 - pr$sd2) < 1e-6) &&
        isTRUE(input$n1_ind == pr$n1) &&
        isTRUE(input$n2_ind == pr$n2)
    }

    output$nota_preset_ind <- shiny::renderUI({
      shiny::req(input$preset_ind)
      if (identical(input$preset_ind, "livre")) return(NULL)
      pr <- presets_independentes()[[input$preset_ind]]
      if (is.null(pr)) return(NULL)
      if (!preset_ind_intacto(pr)) {
        return(shiny::p(
          class = "small text-muted mb-2",
          tr("Parâmetros alterados em relação ao exemplo. ", "Parameters changed from the example. "),
          shiny::actionLink(session$ns("restaurar_preset_ind"), tr("Restaurar exemplo", "Restore example"))
        ))
      }
      shiny::p(class = "small text-muted mb-2", pr$nota)
    })

    # Base padronizada reutilizável: mudar diff_mu, sd1, sd2, n1, n2 ou alpha preserva o sorteio
    base_sim <- shiny::reactive({
      input$sortear
      forma <- if (!is.null(input$forma_ind)) input$forma_ind else "normal"
      gerar_base_indep(forma = forma, n_max = 120L)
    })

    res <- shiny::reactive({
      shiny::req(input$fonte_ind, input$alt_ind, is.finite(input$alpha_ind))

      if (identical(input$fonte_ind, "anorexia")) {
        d_ano <- dados_anorexia_af()
        return(calcular_indep_amostras(d_ano$cb, d_ano$controle, alt = input$alt_ind, alpha = input$alpha_ind))
      }

      if (identical(input$fonte_ind, "resumo")) {
        shiny::validate(
          shiny::need(
            !is.null(input$m1_res) && is.finite(input$m1_res) && !is.null(input$m2_res) && is.finite(input$m2_res),
            tr("Informe valores numéricos para x̄₁ e x̄₂.", "Enter numeric values for x̄₁ and x̄₂.")
          ),
          shiny::need(
            !is.null(input$s1_res) && is.finite(input$s1_res) && input$s1_res > 0 &&
              !is.null(input$s2_res) && is.finite(input$s2_res) && input$s2_res > 0,
            tr("Informe desvios padrão s₁ e s₂ maiores que zero.", "Enter standard deviations s₁ and s₂ greater than zero.")
          ),
          shiny::need(
            !is.null(input$n1_res) && is.finite(input$n1_res) && input$n1_res >= 2 &&
              !is.null(input$n2_res) && is.finite(input$n2_res) && input$n2_res >= 2,
            tr("Informe tamanhos amostrais n₁ ≥ 2 e n₂ ≥ 2.", "Enter sample sizes n₁ ≥ 2 and n₂ ≥ 2.")
          )
        )
        return(calcular_indep_resumos(
          m1 = input$m1_res, s1 = input$s1_res, n1 = input$n1_res,
          m2 = input$m2_res, s2 = input$s2_res, n2 = input$n2_res,
          alt = input$alt_ind, alpha = input$alpha_ind
        ))
      }

      shiny::validate(
        shiny::need(
          !is.null(input$sd1) && is.finite(input$sd1) && input$sd1 > 0 &&
            !is.null(input$sd2) && is.finite(input$sd2) && input$sd2 > 0,
          tr("Informe desvios σ₁ e σ₂ maiores que zero.", "Enter standard deviations σ₁ and σ₂ greater than zero.")
        ),
        shiny::need(
          !is.null(input$n1_ind) && is.finite(input$n1_ind) && input$n1_ind >= 4 && input$n1_ind <= 120 &&
            !is.null(input$n2_ind) && is.finite(input$n2_ind) && input$n2_ind >= 4 && input$n2_ind <= 120,
          tr("Informe tamanhos n₁ e n₂ entre 4 e 120.", "Enter sample sizes n₁ and n₂ between 4 and 120.")
        ),
        shiny::need(!is.null(input$diff_mu) && is.finite(input$diff_mu), tr("Informe a diferença μ₁ − μ₂.", "Enter the difference μ₁ − μ₂."))
      )
      am <- construir_amostras_indep(
        base_sim(), n1 = input$n1_ind, n2 = input$n2_ind,
        diff_mu = input$diff_mu, sd1 = input$sd1, sd2 = input$sd2
      )
      calcular_indep_amostras(am$x, am$y, alt = input$alt_ind, alpha = input$alpha_ind)
    })

    output$vb_dif_ind <- shiny::renderText(fmt_sinal(res()$dif, 2))

    output$vb_dif_ind_sub <- shiny::renderText({
      r <- res()
      if (r$tem_brutos) {
        sprintf(
          "d = %s | P̂(X₁ > X₂) = %s | R² = %s",
          fmt_num(r$d_cohen, 2), fmt_num(r$p_sup, 3), fmt_num(r$r2_desc, 3)
        )
      } else {
        sprintf(
          tr("Tamanho de efeito d = %s | S_p = %s", "Effect size d = %s | S_p = %s"),
          fmt_num(r$d_cohen, 2), fmt_num(r$s_p, 2)
        )
      }
    })

    output$vb_welch_titulo <- shiny::renderText({
      r <- res()
      sprintf(tr("t de Welch (gl = %s; M&B: %s)", "Welch's t (df = %s; M&B: %s)"), fmt_num(r$gl_we, 1), fmt_num(r$gl_we_mb, 0))
    })

    output$vb_welch_val <- shiny::renderText({
      r <- res()
      sprintf("t = %s (%s)", fmt_num(r$t_we, 2), fmt_rot_p(r$p_we, 4))
    })

    output$vb_welch_sub <- shiny::renderText({
      r <- res()
      sprintf(
        tr("ep = %s | IC %s: %s", "se = %s | %s CI: %s"),
        fmt_num(r$ep_we, 3), fmt_pct(1 - r$alpha, 0), fmt_ic(r$ic_we[1], r$ic_we[2], 2)
      )
    })

    output$vb_comp_titulo <- shiny::renderText({
      r <- res()
      sprintf(tr("Decisão Welch (α = %s)", "Welch decision (α = %s)"), fmt_pct(r$alpha, 0))
    })

    output$vb_comp_val <- shiny::renderText({
      if (res()$re_welch) tr("Rejeitar H₀", "Reject H₀") else tr("Não rejeitar H₀", "Do not reject H₀")
    })

    output$vb_comp_sub <- shiny::renderText({
      r <- res()
      aviso_dp <- if (r$alerta_dp) tr("prefira Welch!", "prefer Welch!") else tr("dispersões próximas", "similar spread")
      sprintf(
        tr("Razão máx/mín DP = %s (%s)", "Max/min SD ratio = %s (%s)"),
        fmt_num(r$razao_dp, 2), aviso_dp
      )
    })

    output$titulo_graf_ind <- shiny::renderText({
      if (res()$tem_brutos) {
        tr("Distribuição dos dois grupos (box plots, pontos e médias)", "Two-group distribution (box plots, points and means)")
      } else {
        tr("Intervalos de confiança: Welch vs. variâncias combinadas", "Confidence intervals: Welch vs. pooled variances")
      }
    })

    output$grafico_ind <- shiny::renderPlot({
      r <- res()
      pal <- paleta_modo(modo())

      if (r$tem_brutos) {
        rot <- if (identical(input$fonte_ind, "anorexia")) {
          c(tr("Terapia CB (n₁ = 29)", "CB therapy (n₁ = 29)"), tr("Controle (n₂ = 26)", "Control (n₂ = 26)"))
        } else {
          c(sprintf(tr("Grupo 1 (n₁ = %d)", "Group 1 (n₁ = %d)"), r$n1), sprintf(tr("Grupo 2 (n₂ = %d)", "Group 2 (n₂ = %d)"), r$n2))
        }
        df <- data.frame(
          grupo = factor(c(rep(rot[1], r$n1), rep(rot[2], r$n2)), levels = rot),
          valor = c(r$x, r$y),
          stringsAsFactors = FALSE
        )
        df_med <- data.frame(
          grupo = factor(rot, levels = rot),
          media = c(r$m1, r$m2),
          stringsAsFactors = FALSE
        )

        pos_jit <- ggplot2::position_jitter(width = 0.09, height = 0, seed = 42)

        ggplot2::ggplot(df, ggplot2::aes(x = grupo, y = valor, fill = grupo)) +
          ggplot2::geom_boxplot(alpha = 0.55, width = 0.44, outlier.shape = NA, colour = pal$texto) +
          ggplot2::geom_point(position = pos_jit, size = 2.0, alpha = 0.72, colour = pal$texto) +
          ggplot2::geom_point(
            data = df_med,
            ggplot2::aes(x = grupo, y = media),
            inherit.aes = FALSE, shape = 23, size = 3.8,
            fill = pal$referencia, colour = pal$linha, stroke = 0.9
          ) +
          ggplot2::scale_fill_manual(values = c(pal$destaque, pal$neutro)) +
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          ggplot2::labs(
            title = sprintf(
              tr("Diferença de médias = %s | IC %s Welch %s", "Mean difference = %s | %s Welch CI %s"),
              fmt_sinal(r$dif, 2), fmt_pct(1 - r$alpha, 0), fmt_ic(r$ic_we[1], r$ic_we[2], 2)
            ),
            subtitle = sprintf(
              tr("Grupo 1: média %s (DP %s) | Grupo 2: média %s (DP %s)", "Group 1: mean %s (SD %s) | Group 2: mean %s (SD %s)"),
              fmt_num(r$m1, 2), fmt_num(r$s1, 2), fmt_num(r$m2, 2), fmt_num(r$s2, 2)
            ),
            x = NULL,
            y = if (identical(input$fonte_ind, "anorexia")) tr("Variação de peso (lb)", "Weight change (lb)") else tr("Valor observado", "Observed value"),
            caption = com_cores(
              tr("Losangos {referencia_pl}: médias amostrais | Traço central da caixa: mediana", "{Referencia} diamonds: sample means | Box midline: median"),
              modo()
            )
          ) +
          tema_grafico(modo())
      } else {
        rot <- c(
          sprintf(tr("t de Welch (gl = %s)", "Welch's t (df = %s)"), fmt_num(r$gl_we, 1)),
          sprintf(tr("t combinado (gl = %s)", "Pooled t (df = %s)"), fmt_num(r$gl_eq, 0))
        )
        df_ic <- data.frame(
          metodo = factor(rot, levels = rev(rot)),
          est = c(r$dif, r$dif),
          inf = c(r$ic_we[1], r$ic_eq[1]),
          sup = c(r$ic_we[2], r$ic_eq[2]),
          papel = c("destaque", "apoio"),
          stringsAsFactors = FALSE
        )

        ggplot2::ggplot(df_ic, ggplot2::aes(y = metodo, x = est, xmin = inf, xmax = sup, colour = papel)) +
          ggplot2::geom_vline(xintercept = 0, colour = pal$referencia, linetype = "dashed", linewidth = 0.9) +
          ggplot2::geom_errorbar(width = 0.22, linewidth = 1.2, orientation = "y") +
          ggplot2::geom_point(size = 3.6) +
          ggplot2::scale_colour_manual(values = c(destaque = pal$destaque, apoio = pal$apoio)) +
          ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
          ggplot2::labs(
            title = sprintf(
              tr("Diferença = %s | ep: Welch %s vs. comb. %s", "Difference = %s | se: Welch %s vs. pooled %s"),
              fmt_sinal(r$dif, 2), fmt_num(r$ep_we, 2), fmt_num(r$ep_eq, 2)
            ),
            subtitle = sprintf(
              tr("n₁ = %s (s₁ = %s) vs. n₂ = %s (s₂ = %s) | IC bilateral %s", "n₁ = %s (s₁ = %s) vs. n₂ = %s (s₂ = %s) | %s two-sided CI"),
              fmt_num(r$n1, 0), fmt_num(r$s1, 2), fmt_num(r$n2, 0), fmt_num(r$s2, 2), fmt_pct(1 - r$alpha, 0)
            ),
            x = expression(mu[1] - mu[2]),
            y = NULL,
            caption = com_cores(
              tr("Tracejado {referencia}: igualdade sob H0 (zero)", "{Referencia} dashed line: equality under H0 (zero)"),
              modo()
            )
          ) +
          tema_grafico(modo())
      }
    }, alt = shiny::reactive({
      r <- res()
      sprintf(
        tr(
          "Comparação de dois grupos independentes com diferença de médias %s, t de Welch %s (valor-p %s) e IC %s %s.",
          "Comparison of two independent groups with mean difference %s, Welch t %s (p-value %s) and %s CI %s."
        ),
        fmt_sinal(r$dif, 2), fmt_num(r$t_we, 2), fmt_valor_p(r$p_we, 4),
        fmt_pct(1 - r$alpha, 0), fmt_ic(r$ic_we[1], r$ic_we[2], 2)
      )
    }))

    output$tabela_ind <- shiny::renderUI({
      r <- res()
      conf_txt <- fmt_pct(1 - r$alpha, 0)
      testes <- c(
        tr("F de variâncias (S₁²/S₂²)", "Variance F (S₁²/S₂²)"),
        tr("t combinado (σ₁ = σ₂)", "Pooled t (σ₁ = σ₂)"),
        tr("t de Welch (gl R / M&B)", "Welch's t (R / M&B df)")
      )
      eps <- c("—", fmt_num(r$ep_eq, 3), fmt_num(r$ep_we, 3))
      estats <- c(fmt_num(r$f_stat, 3), fmt_num(r$t_eq, 3), fmt_num(r$t_we, 3))
      gls <- c(
        sprintf(tr("%s; %s", "%s, %s"), fmt_num(r$gl_f[1], 0), fmt_num(r$gl_f[2], 0)),
        fmt_num(r$gl_eq, 0),
        sprintf("%s / %s", fmt_num(r$gl_we, 1), fmt_num(r$gl_we_mb, 0))
      )
      pvals <- c(fmt_valor_p(r$p_f, 4), fmt_valor_p(r$p_eq, 4), fmt_valor_p(r$p_we, 4))
      ics <- c(
        fmt_ic(r$ic_f[1], r$ic_f[2], 2),
        fmt_ic(r$ic_eq[1], r$ic_eq[2], 2),
        fmt_ic(r$ic_we[1], r$ic_we[2], 2)
      )

      if (r$tem_brutos) {
        testes <- c(testes, "Wilcoxon / Mann-Whitney")
        eps <- c(eps, "—")
        # O "W" de wilcox.test() é o U de Mann-Whitney (M&B eq. 13.22), não a soma de postos W_S
        estats <- c(estats, sprintf("U = %s", fmt_num(r$w_stat, 1)))
        gls <- c(gls, "—")
        pvals <- c(pvals, fmt_valor_p(r$p_wilcox, 4))
        ics <- c(ics, fmt_ic(r$ic_wilcox[1], r$ic_wilcox[2], 2))
      }

      df <- data.frame(
        Teste = testes, EP = eps, Estat = estats, GL = gls, ValorP = pvals, IC = ics,
        stringsAsFactors = FALSE
      )
      names(df) <- c(
        tr("Método", "Method"),
        tr("ep", "se"),
        tr("Estatística", "Statistic"),
        tr("gl", "df"),
        tr("Valor-p", "p-value"),
        sprintf(tr("IC %s", "%s CI"), conf_txt)
      )
      tabela_html(df, c("", "num", "num", "num", "num", "num"))
    })

    output$leitura_ind <- shiny::renderUI({
      r <- res()
      unilateral <- !identical(r$alt, "bilateral")
      extra_uni <- if (unilateral) {
        lim_txt <- if (identical(r$alt, "maior")) {
          sprintf("μ₁ − μ₂ ≥ %s", fmt_num(r$lim_we[1], 2))
        } else {
          sprintf("μ₁ − μ₂ ≤ %s", fmt_num(r$lim_we[2], 2))
        }
        sprintf(
          tr(" Limite unilateral %s (dual de Welch): %s.", " One-sided %s bound (Welch dual): %s."),
          fmt_pct(1 - r$alpha, 0), lim_txt
        )
      } else {
        ""
      }

      nota_mb <- if (abs(r$p_we - r$p_we_mb) >= 0.0001) {
        sprintf(
          tr(" Com gl arredondado de Morettin e Bussab (%d), o valor-p fica em %s.", " With Morettin and Bussab's rounded df (%d), the p-value is %s."),
          r$gl_we_mb, fmt_valor_p(r$p_we_mb, 4)
        )
      } else {
        ""
      }

      txt <- if (r$re_welch) {
        sprintf(
          tr(
            "Ao nível α = %s, o teste t de Welch rejeita H₀: μ₁ = μ₂ (valor-p = %s ≤ α).%s%s",
            "At level α = %s, Welch's t test rejects H₀: μ₁ = μ₂ (p-value = %s ≤ α).%s%s"
          ),
          fmt_num(r$alpha, 2), fmt_valor_p(r$p_we, 4), extra_uni, nota_mb
        )
      } else {
        sprintf(
          tr(
            "Ao nível α = %s, o teste t de Welch não rejeita H₀: μ₁ = μ₂ (valor-p = %s > α); zero permanece plausível no intervalo correspondente.%s%s",
            "At level α = %s, Welch's t test does not reject H₀: μ₁ = μ₂ (p-value = %s > α); zero remains plausible inside the matching interval.%s%s"
          ),
          fmt_num(r$alpha, 2), fmt_valor_p(r$p_we, 4), extra_uni, nota_mb
        )
      }
      shiny::p(class = "mb-0 small", txt)
    })
  })
}
