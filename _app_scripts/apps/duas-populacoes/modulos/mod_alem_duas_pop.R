# =============================================================================
# Script:  mod_alem_duas_pop.R (Para ir além: permutação e robustez)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-07
#
# Entrada:
#   - Preset (incluindo Cunningham Tabela 3.8 exata e Agresti & Finlay Ex. 7.7),
#     estatística de permutação (média, mediana ou postos), forma populacional,
#     deslocamento δ, tamanhos n₁ e n₂ e número de permutações B
# Saída:
#   - Value boxes, distribuição nula de permutação, comparação de valores-p na
#     amostra atual, tabela de poder/tamanho empírico em 400 estudos simulados
#     e cartões Entenda e Cuidados
# =============================================================================

texto_alem_duas_pop <- function() {
  tr(
    shiny::withMathJax(
      shiny::p(
        "Em experimentos aleatorizados, a incerteza estatística não precisa vir de uma população normal infinita: pode",
        "vir do próprio mecanismo físico que sorteou quais unidades receberiam o tratamento (Cunningham, capítulo 3,",
        "seção 3.7). Sob a hipótese nula aguda de Fisher (", shiny::em("Fisher's sharp null"), "), \\(H_0: Y_i^1 = Y_i^0\\) para toda",
        "unidade \\(i\\) (eq. 3.32), os dois resultados potenciais de cada unidade passam a ser conhecidos, e a",
        "estatística pode ser recalculada em qualquer atribuição. Se o desenho sorteou \\(n_1\\) tratados entre",
        "\\(n_1 + n_2\\) unidades, cada uma das \\(\\binom{n_1 + n_2}{n_1}\\) atribuições tem probabilidade",
        "\\(1/\\binom{n_1 + n_2}{n_1}\\); no enquadramento amostral, o mesmo vale quando as duas distribuições",
        "populacionais são idênticas. Quando \\(\\binom{n_1 + n_2}{n_1}\\) é",
        "pequeno (como as \\(\\binom{8}{4} = 70\\) atribuições da Tabela 3.8 de Cunningham), enumera-se a distribuição",
        "exata; quando é grande, sorteiam-se \\(B\\) permutações e calcula-se \\((1 + \\#\\{|T^*| \\ge |T_{\\text{obs}}|\\})/(1 + B)\\),",
        "que mantém a validade \\(P_{H_0}(p \\le \\alpha) \\le \\alpha\\) para qualquer \\(B\\) (Phipson e Smyth, 2010).",
        "A enumeração completa já é válida por construção: é um valor-p condicional dado o conjunto combinado das",
        "observações, cujas estatísticas de ordem são suficientes sob \\(H_0\\) (Casella e Berger, Exemplo 6.2.5,",
        "eq. 8.3.10 e Definição 8.3.26)."
      ),
      shiny::p(
        "A flexibilidade central da inferência por aleatorização está na escolha da estatística \\(T\\) (Cunningham,",
        "seção 3.7, eqs. 3.34–3.37). Permutar a diferença de médias \\(|\\bar{X}_1 - \\bar{X}_2|\\) dispensa normalidade",
        "para controlar o Erro Tipo I sob permutabilidade, mas o poder continua sensível a caudas pesadas, uma vez que a",
        "média amostral tem ponto de ruptura igual a zero (Casella e Berger, seção 10.2.1, Definição 10.2.2). Já permutar",
        "a diferença de medianas (ponto de ruptura de 50%) ou a diferença de postos médios — cuja distribuição exata de",
        "permutação é precisamente o teste de Wilcoxon-Mann-Whitney (Agresti e Finlay, seção 7.7, p. 205) — protege o",
        "poder sob assimetria forte e contaminação por ", shiny::em("outliers"), ". Sob normalidade, o Wilcoxon perde pouco: sua",
        "eficiência relativa assintótica frente ao teste \\(t\\) é \\(3/\\pi \\approx 95{,}5\\%\\) (Lehmann, 1975). A mediana",
        "perde mais; como estimador, tem eficiência \\(2/\\pi \\approx 64\\%\\) em relação à média na normal e \\(200\\%\\)",
        "na dupla exponencial (Casella e Berger, Definição 10.1.16 e Exemplo 10.2.4)."
      ),
      shiny::p(
        class = "mb-0",
        shiny::strong("Experimente:"),
        " comece pela Tabela 3.8 de Cunningham para ver as 70 permutações exatas e troque a estatística entre média,",
        "mediana e postos sem re-sortear os dados; depois abra os cenários de exponenciais deslocadas e de mistura com",
        "10% de ", shiny::em("outliers"), " para comparar o poder empírico em 400 estudos."
      )
    ),
    shiny::withMathJax(
      shiny::p(
        "In randomized experiments, statistical inference does not have to rely on an infinite normal superpopulation:",
        "it can rest directly on the known random assignment of units to treatment and control (Cunningham, chapter 3,",
        "section 3.7). Under Fisher's sharp null hypothesis, \\(H_0: Y_i^1 = Y_i^0\\) for every unit \\(i\\) (eq. 3.32),",
        "both potential outcomes of each unit are known, so the statistic can be recomputed under any assignment. If",
        "the design drew \\(n_1\\) treated units out of \\(n_1 + n_2\\), each of the \\(\\binom{n_1 + n_2}{n_1}\\)",
        "assignments has probability \\(1/\\binom{n_1 + n_2}{n_1}\\); in the two-sample sampling model, the same holds",
        "when both population distributions are identical. When",
        "\\(\\binom{n_1 + n_2}{n_1}\\) is small (such as the \\(\\binom{8}{4} = 70\\) assignments in Cunningham's Table 3.8),",
        "all partitions are enumerated exactly; when it is astronomical, drawing \\(B\\) random permutations and computing",
        "\\((1 + \\#\\{|T^*| \\ge |T_{\\text{obs}}|\\})/(1 + B)\\) keeps p-value validity",
        "\\(P_{H_0}(p \\le \\alpha) \\le \\alpha\\) for any \\(B\\) (Phipson and Smyth, 2010). Full enumeration is valid",
        "by construction: it is a conditional p-value given the pooled observations, whose order statistics are",
        "sufficient under \\(H_0\\) (Casella and Berger, Example 6.2.5, eq. 8.3.10 and Definition 8.3.26)."
      ),
      shiny::p(
        "A major advantage of randomization inference is freedom to choose the test statistic \\(T\\) (Cunningham,",
        "section 3.7, eqs. 3.34–3.37). Permuting the mean difference \\(|\\bar{X}_1 - \\bar{X}_2|\\) needs no normality",
        "to control Type I error under exchangeability, yet still loses power under heavy tails because the sample mean",
        "has breakdown point 0 (Casella and Berger, section 10.2.1, Definition 10.2.2). Permuting the median difference",
        "(50% breakdown point) or the mean-rank difference — whose exact permutation distribution ", shiny::em("is"), " the",
        "Wilcoxon-Mann-Whitney test (Agresti and Finlay, section 7.7, p. 205) — sustains power under strong skewness and",
        "outlier contamination. Under normality, Wilcoxon loses little: its asymptotic relative efficiency against \\(t\\)",
        "is \\(3/\\pi \\approx 95.5\\%\\) (Lehmann, 1975). The median loses more; as an estimator, its efficiency relative to",
        "the mean is \\(2/\\pi \\approx 64\\%\\) under normality and \\(200\\%\\) under the Laplace distribution (Casella and",
        "Berger, Definition 10.1.16 and Example 10.2.4)."
      ),
      shiny::p(
        class = "mb-0",
        shiny::strong("Try it:"),
        " start with Cunningham's Table 3.8 to inspect all 70 exact partitions and switch the statistic across mean,",
        "median and ranks on the exact same data; then open the shifted-exponential and 10%-outlier presets to compare",
        "empirical power across 400 simulated studies."
      )
    )
  )
}

cuidados_alem_duas_pop <- function() {
  tr(
    list(
      "Nula aguda vs. nula fraca (só médias iguais)" = paste(
        "o teste de permutação é exato para a nula aguda de Fisher (Yᵢ¹ = Yᵢ⁰ para todo i), que implica distribuições",
        "idênticas nos dois grupos, mas não para a nula fraca H₀: μ₁ = μ₂. Quando μ₁ = μ₂, σ₁ ≠ σ₂ e n₁ ≠ n₂ (cenário de",
        "heterocedasticidade desbalanceada, com o grupo menor mais disperso), a permutação de X̄₁ − X̄₂ rejeita bem acima",
        "de α, como o t combinado; no caso inverso, ela fica conservadora. O t de Welch fica perto de α nos dois casos."
      ),
      "Permutação ≠ bootstrap" = shiny::tagList(
        "o ", shiny::em("bootstrap"), " reamostra com reposição para medir incerteza amostral na estimação; o teste de permutação embaralha ",
        "os rótulos de grupo sem reposição (mantendo n₁ e n₂ fixos quando o desenho os fixou) para gerar a distribuição ",
        "exata sob H₀ (Cunningham, seção 3.7)."
      ),
      "Evite valor-p Monte Carlo igual a zero" = paste(
        "calcular #{|T*| ≥ |T_obs|}/B pode dar p = 0 e, sob H₀ sem empates, dá P(p ≤ k/B) = (k + 1)/(B + 1) > k/B para",
        "todo k < B, um valor-p liberal. Somar 1 ao numerador e ao denominador inclui a própria partição observada e",
        "restaura P(p ≤ α) ≤ α (Phipson e Smyth, 2010)."
      ),
      "O que Wilcoxon realmente testa sob assimetria" = paste(
        "Wilcoxon-Mann-Whitney compara deslocamento de posição apenas quando os dois grupos têm a mesma forma",
        "distribucional; se formas e assimetrias diferirem entre os grupos, ele continua válido para testar distribuições",
        "idênticas, mas não testa igualdade de médias nem de medianas. Agresti e Finlay (seção 7.7, p. 205) formulam o",
        "teste com H₀ de distribuições idênticas e Hₐ de deslocamento com a mesma forma."
      )
    ),
    list(
      "Sharp null vs. weak null (equal means only)" = paste(
        "the permutation test is exact for Fisher's sharp null (Yᵢ¹ = Yᵢ⁰ for every i), which implies identical",
        "distributions in both groups, but not for the weak null H₀: μ₁ = μ₂. When μ₁ = μ₂, σ₁ ≠ σ₂ and n₁ ≠ n₂",
        "(unbalanced heteroscedasticity scenario, smaller group more dispersed), permuting X̄₁ − X̄₂ rejects well above α,",
        "as does pooled t; in the reverse case it turns conservative. Welch's t stays close to α in both cases."
      ),
      "Permutation ≠ bootstrap" = paste(
        "bootstrap resamples with replacement to quantify sampling uncertainty; permutation testing shuffles group labels",
        "without replacement (holding n₁ and n₂ fixed when the design fixed them) to generate the null randomization",
        "distribution (Cunningham, section 3.7)."
      ),
      "Never report a zero Monte Carlo p-value" = paste(
        "computing #{|T*| ≥ |T_obs|}/B can yield p = 0 and, under H₀ without ties, gives P(p ≤ k/B) = (k + 1)/(B + 1) >",
        "k/B for every k < B, a liberal p-value. Adding 1 to numerator and denominator counts the observed assignment and",
        "restores P(p ≤ α) ≤ α (Phipson and Smyth, 2010)."
      ),
      "What Wilcoxon actually tests under skewness" = paste(
        "Wilcoxon-Mann-Whitney tests pure location shift only when both groups share the same distributional shape; if",
        "shapes and skewness differ across groups, it remains valid for testing identical distributions, not equality of",
        "means or medians. Agresti and Finlay (section 7.7, p. 205) state the test with H₀ of identical distributions and",
        "Hₐ of a shift with the same shape."
      )
    )
  )
}

mod_alem_duas_pop_ui <- function(id) {
  ns <- shiny::NS(id)
  pr_lista <- presets_permutacao()
  escolhas_pr <- stats::setNames(names(pr_lista), purrr::map_chr(pr_lista, "rotulo"))

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 340,
      shiny::selectInput(ns("preset_perm"), tr("Exemplo ou cenário", "Example or scenario"), choices = escolhas_pr, selected = "cunningham_tcc"),
      shiny::uiOutput(ns("nota_preset_perm")),
      shiny::radioButtons(
        ns("fonte_perm"),
        tr("Conjunto analisado", "Analyzed dataset"),
        choices = stats::setNames(
          c("tcc", "anorexia", "sim"),
          c(
            tr("Cunningham Tabela 3.8 (exato, 70 partições)", "Cunningham Table 3.8 (exact, 70 partitions)"),
            tr("Anorexia real (Agresti & Finlay Ex. 7.7)", "Real anorexia (Agresti & Finlay Ex. 7.7)"),
            tr("Simulação com estudo de poder (400 réplicas)", "Simulation with power study (400 replicates)")
          )
        ),
        selected = "tcc"
      ),
      shiny::radioButtons(
        ns("estat_perm"),
        tr("Estatística permutada T", "Permuted statistic T"),
        choices = stats::setNames(
          c("media", "mediana", "postos"),
          c(
            tr("Diferença de médias (X̄₁ − X̄₂)", "Mean difference (X̄₁ − X̄₂)"),
            tr("Diferença de medianas (M₁ − M₂)", "Median difference (M₁ − M₂)"),
            tr("Diferença de postos médios (R̄₁ − R̄₂)", "Mean-rank difference (R̄₁ − R̄₂)")
          )
        ),
        selected = "media"
      ),
      shiny::conditionalPanel(
        condition = "input.fonte_perm == 'sim'",
        ns = ns,
        shiny::selectInput(
          ns("cenario_perm"),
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
        shiny::sliderInput(ns("delta_perm"), tr("Deslocamento real δ = μ₁ − μ₂", "True shift δ = μ₁ − μ₂"), min = 0, max = 8, value = 3, step = 0.5),
        bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::numericInput(ns("n1_perm"), tr("Tamanho n₁", "Size n₁"), value = 20, min = 5, max = 60, step = 1),
          shiny::numericInput(ns("n2_perm"), tr("Tamanho n₂", "Size n₂"), value = 20, min = 5, max = 60, step = 1)
        ),
        bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::numericInput(ns("sd1_perm"), tr("DP σ₁", "SD σ₁"), value = 5, min = 0.5, max = 30, step = 0.5),
          shiny::numericInput(ns("sd2_perm"), tr("DP σ₂", "SD σ₂"), value = 5, min = 0.5, max = 30, step = 0.5)
        )
      ),
      shiny::conditionalPanel(
        condition = "input.fonte_perm != 'tcc'",
        ns = ns,
        shiny::selectInput(
          ns("b_perm"),
          tr("Permutações Monte Carlo (B)", "Monte Carlo permutations (B)"),
          choices = c("500" = 500L, "1.000" = 1000L, "2.000" = 2000L),
          selected = 1000L
        ),
        shiny::actionButton(ns("rodar_perm"), tr("Sortear novas permutações / amostras", "Draw new permutations / samples"), class = "btn-sm btn-primary mb-2")
      ),
      shiny::sliderInput(ns("alpha_perm"), tr("Nível de significância α", "Significance level α"), min = 0.01, max = 0.10, value = 0.05, step = 0.01)
    ),
    bslib::layout_columns(
      fill = FALSE,
      bslib::value_box(
        title = shiny::textOutput(ns("vb_obs_perm_titulo")),
        value = shiny::textOutput(ns("vb_obs_perm")),
        shiny::textOutput(ns("vb_obs_perm_sub")),
        theme = "primary"
      ),
      bslib::value_box(
        title = shiny::textOutput(ns("vb_pperm_titulo")),
        value = shiny::textOutput(ns("vb_pperm")),
        shiny::textOutput(ns("vb_pperm_sub")),
        theme = "info"
      ),
      bslib::value_box(
        title = shiny::textOutput(ns("vb_rob_titulo")),
        value = shiny::textOutput(ns("vb_rob_val")),
        shiny::textOutput(ns("vb_rob_sub")),
        theme = NULL
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(shiny::textOutput(ns("titulo_graf_perm"))),
        bslib::card_body(shiny::plotOutput(ns("grafico_perm"), height = "370px"))
      ),
      bslib::card(
        bslib::card_header(tr("Comparação: permutação, t de Welch, t combinado e Wilcoxon", "Comparison: permutation, Welch's t, pooled t and Wilcoxon")),
        bslib::card_body(
          shiny::uiOutput(ns("tabela_perm")),
          shiny::uiOutput(ns("bloco_poder_mc"))
        )
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(texto_alem_duas_pop())
      ),
      cartao_cuidados(tr("Cuidados", "Watch out"), cuidados_alem_duas_pop())
    )
  )
}

mod_alem_duas_pop_server <- function(id, modo = shiny::reactive("light")) {
  shiny::moduleServer(id, function(input, output, session) {
    aplicar_preset_perm <- function(chave) {
      pr_all <- presets_permutacao()
      if (is.null(pr_all[[chave]])) return(invisible(NULL))
      pr <- pr_all[[chave]]
      shiny::updateRadioButtons(session, "fonte_perm", selected = pr$fonte)
      shiny::updateRadioButtons(session, "estat_perm", selected = pr$estat)
      shiny::updateSelectInput(session, "cenario_perm", selected = pr$cenario)
      shiny::updateSliderInput(session, "delta_perm", value = pr$delta)
      shiny::updateNumericInput(session, "n1_perm", value = pr$n1)
      shiny::updateNumericInput(session, "n2_perm", value = pr$n2)
      shiny::updateNumericInput(session, "sd1_perm", value = pr$sd1)
      shiny::updateNumericInput(session, "sd2_perm", value = pr$sd2)
      shiny::updateSelectInput(session, "b_perm", selected = as.character(pr$b_perm))
      shiny::updateSliderInput(session, "alpha_perm", value = pr$alpha)
    }

    shiny::observeEvent(input$preset_perm, ignoreInit = TRUE, {
      shiny::req(input$preset_perm)
      aplicar_preset_perm(input$preset_perm)
    })

    shiny::observeEvent(input$restaurar_preset_perm, {
      shiny::req(input$preset_perm)
      aplicar_preset_perm(input$preset_perm)
    })

    preset_perm_intacto <- function(pr) {
      base_ok <- identical(input$fonte_perm, pr$fonte) &&
        identical(input$estat_perm, pr$estat) &&
        isTRUE(abs(input$alpha_perm - pr$alpha) < 1e-6)
      if (!base_ok) return(FALSE)
      if (identical(pr$fonte, "tcc")) return(TRUE)
      if (identical(pr$fonte, "anorexia")) return(as.integer(input$b_perm) == pr$b_perm)
      identical(input$cenario_perm, pr$cenario) &&
        isTRUE(abs(input$delta_perm - pr$delta) < 1e-6) &&
        isTRUE(input$n1_perm == pr$n1) &&
        isTRUE(input$n2_perm == pr$n2) &&
        isTRUE(abs(input$sd1_perm - pr$sd1) < 1e-6) &&
        isTRUE(abs(input$sd2_perm - pr$sd2) < 1e-6) &&
        isTRUE(as.integer(input$b_perm) == pr$b_perm)
    }

    output$nota_preset_perm <- shiny::renderUI({
      shiny::req(input$preset_perm)
      pr <- presets_permutacao()[[input$preset_perm]]
      if (is.null(pr)) return(NULL)
      if (!preset_perm_intacto(pr)) {
        return(shiny::p(
          class = "small text-muted mb-2",
          tr("Parâmetros alterados em relação ao exemplo. ", "Parameters changed from the example. "),
          shiny::actionLink(session$ns("restaurar_preset_perm"), tr("Restaurar exemplo", "Restore example"))
        ))
      }
      shiny::p(class = "small text-muted mb-2", pr$nota)
    })

    # Amostra base e matriz de 400 estudos padronizados: mudam apenas no botão ou na forma
    base_amostra_sim <- shiny::reactive({
      input$rodar_perm
      cen <- if (!is.null(input$cenario_perm)) input$cenario_perm else "normal"
      gerar_base_indep(forma = cen, n_max = 60L)
    })

    base_poder_sim <- shiny::reactive({
      input$rodar_perm
      cen <- if (!is.null(input$cenario_perm)) input$cenario_perm else "normal"
      gerar_base_poder_mc(cenario = cen, r_estudos = 400L, n_max = 60L)
    })

    amostras_atuais <- shiny::reactive({
      shiny::req(input$fonte_perm)
      if (identical(input$fonte_perm, "tcc")) {
        d <- dados_tcc_cunningham()
        return(list(x = d$tratados, y = d$controles))
      }
      if (identical(input$fonte_perm, "anorexia")) {
        d <- dados_anorexia_af()
        return(list(x = d$cb, y = d$controle))
      }
      shiny::validate(
        shiny::need(
          !is.null(input$n1_perm) && is.finite(input$n1_perm) && input$n1_perm >= 5 && input$n1_perm <= 60 &&
            !is.null(input$n2_perm) && is.finite(input$n2_perm) && input$n2_perm >= 5 && input$n2_perm <= 60,
          tr("Informe tamanhos n₁ e n₂ entre 5 e 60.", "Enter sample sizes n₁ and n₂ between 5 and 60.")
        ),
        shiny::need(
          !is.null(input$sd1_perm) && is.finite(input$sd1_perm) && input$sd1_perm > 0 &&
            !is.null(input$sd2_perm) && is.finite(input$sd2_perm) && input$sd2_perm > 0,
          tr("Informe desvios σ₁ e σ₂ maiores que zero.", "Enter standard deviations σ₁ and σ₂ greater than zero.")
        ),
        shiny::need(!is.null(input$delta_perm) && is.finite(input$delta_perm), tr("Informe o deslocamento δ.", "Enter shift δ."))
      )
      construir_amostras_indep(
        base_amostra_sim(),
        n1 = input$n1_perm, n2 = input$n2_perm,
        diff_mu = input$delta_perm, sd1 = input$sd1_perm, sd2 = input$sd2_perm
      )
    })

    # Índices de permutação reutilizados ao trocar a estatística T na mesma amostra
    indices_atuais <- shiny::reactive({
      input$rodar_perm
      am <- amostras_atuais()
      n1 <- length(am$x); n2 <- length(am$y)
      if (choose(n1 + n2, n1) <= 2000) return(NULL)
      b <- as.integer(input$b_perm %||% 1000L)
      gerar_indices_perm(n1 + n2, n1, b)
    })

    sim <- shiny::reactive({
      shiny::req(input$estat_perm)
      am <- amostras_atuais()
      b <- as.integer(input$b_perm %||% 1000L)
      avaliar_permutacao(
        am$x, am$y,
        estat = input$estat_perm,
        b_perm = b,
        exato_se_pequeno = TRUE,
        indices_perm = indices_atuais()
      )
    })

    params_poder_raw <- shiny::reactive({
      if (!identical(input$fonte_perm, "sim")) return(NULL)
      shiny::req(is.finite(input$n1_perm), is.finite(input$n2_perm), is.finite(input$delta_perm), is.finite(input$sd1_perm), is.finite(input$sd2_perm), is.finite(input$alpha_perm))
      list(
        n1 = input$n1_perm, n2 = input$n2_perm, delta = input$delta_perm,
        sd1 = input$sd1_perm, sd2 = input$sd2_perm, alpha = input$alpha_perm
      )
    })
    params_poder <- shiny::debounce(params_poder_raw, 180)

    poder_mc <- shiny::reactive({
      pars <- params_poder()
      if (is.null(pars)) return(NULL)
      avaliar_poder_mc(
        base_poder_sim(),
        n1 = pars$n1, n2 = pars$n2, delta = pars$delta,
        sd1 = pars$sd1, sd2 = pars$sd2, alpha = pars$alpha, b_mc = 199L
      )
    })

    nome_estat_curto <- function(est) {
      switch(
        est,
        media = tr("X̄₁ − X̄₂", "X̄₁ − X̄₂"),
        mediana = tr("M₁ − M₂", "M₁ − M₂"),
        postos = tr("R̄₁ − R̄₂", "R̄₁ − R̄₂")
      )
    }

    output$vb_obs_perm_titulo <- shiny::renderText({
      sprintf(tr("Estatística observada (%s)", "Observed statistic (%s)"), nome_estat_curto(sim()$estat))
    })

    output$vb_obs_perm <- shiny::renderText(fmt_sinal(sim()$diff_obs, 2))

    output$vb_obs_perm_sub <- shiny::renderText({
      s <- sim()
      if (s$exato) {
        sprintf(tr("Enumeração exata: %s partições", "Exact enumeration: %s partitions"), fmt_num(s$n_particoes, 0))
      } else {
        sprintf(tr("Monte Carlo: B = %s permutações", "Monte Carlo: B = %s permutations"), fmt_num(s$n_particoes, 0))
      }
    })

    output$vb_pperm_titulo <- shiny::renderText({
      if (sim()$exato) tr("Valor-p exato de permutação", "Exact permutation p-value") else tr("Valor-p de permutação (válido)", "Permutation p-value (valid)")
    })

    output$vb_pperm <- shiny::renderText(fmt_valor_p(sim()$p_perm, 4))

    output$vb_pperm_sub <- shiny::renderText({
      s <- sim()
      sprintf("t Welch: %s | Wilcoxon: %s", fmt_valor_p(s$p_t_we, 4), fmt_valor_p(s$p_wilcox, 4))
    })

    output$vb_rob_titulo <- shiny::renderText({
      pm <- poder_mc()
      if (is.null(pm)) {
        sprintf(tr("Decisão na amostra (α = %s)", "Sample decision (α = %s)"), fmt_pct(input$alpha_perm, 0))
      } else if (pm$sob_h0) {
        sprintf(tr("Erro Tipo I empírico (400 estudos, α = %s)", "Empirical Type I error (400 studies, α = %s)"), fmt_pct(pm$alpha, 0))
      } else {
        sprintf(tr("Poder empírico (400 estudos, α = %s)", "Empirical power (400 studies, α = %s)"), fmt_pct(pm$alpha, 0))
      }
    })

    output$vb_rob_val <- shiny::renderText({
      pm <- poder_mc()
      if (is.null(pm)) {
        if (sim()$p_perm <= input$alpha_perm) tr("Rejeitar H₀", "Reject H₀") else tr("Não rejeitar H₀", "Do not reject H₀")
      } else {
        sprintf("Wilcoxon %s vs. Welch %s", fmt_pct(pm$taxa_wilcox, 1), fmt_pct(pm$taxa_welch, 1))
      }
    })

    output$vb_rob_sub <- shiny::renderText({
      pm <- poder_mc()
      if (is.null(pm)) {
        s <- sim()
        sprintf("n₁ = %d, n₂ = %d", length(s$x), length(s$y))
      } else {
        sprintf(
          tr("Perm. média: %s | perm. mediana: %s | t comb.: %s", "Mean perm.: %s | median perm.: %s | pooled t: %s"),
          fmt_pct(pm$taxa_perm_media, 1), fmt_pct(pm$taxa_perm_mediana, 1), fmt_pct(pm$taxa_pooled, 1)
        )
      }
    })

    output$titulo_graf_perm <- shiny::renderText({
      if (sim()$exato) {
        tr("Distribuição exata de aleatorização sob a nula aguda de Fisher", "Exact randomization distribution under Fisher's sharp null")
      } else {
        tr("Distribuição nula de permutação aleatória", "Random-permutation null distribution")
      }
    })

    output$grafico_perm <- shiny::renderPlot({
      s <- sim()
      pal <- paleta_modo(modo())
      corte <- abs(s$diff_obs)
      df <- data.frame(
        diff = s$diffs_perm,
        extremo = ifelse(abs(s$diffs_perm) >= corte - 1e-12, "cauda", "centro"),
        stringsAsFactors = FALSE
      )

      rot_x <- switch(
        s$estat,
        media = tr("Diferença de médias sob permutação", "Permuted mean difference"),
        mediana = tr("Diferença de medianas sob permutação", "Permuted median difference"),
        postos = tr("Diferença de postos médios sob permutação", "Permuted mean-rank difference")
      )

      # Na enumeração exata a distribuição é discreta: uma barra por valor, para que as barras em ±|observado|
      # (que entram no valor-p) apareçam inteiras; no Monte Carlo, histograma comum
      camada_dist <- if (s$exato) {
        df_cont <- stats::aggregate(
          list(n = rep(1L, nrow(df))),
          by = list(diff = round(df$diff, 6), extremo = df$extremo),
          FUN = sum
        )
        valores <- sort(unique(df_cont$diff))
        largura <- if (length(valores) > 1) 0.8 * min(diff(valores)) else 0.5
        ggplot2::geom_col(data = df_cont, ggplot2::aes(x = diff, y = n, fill = extremo), width = largura, alpha = 0.88)
      } else {
        ggplot2::geom_histogram(bins = 30L, colour = pal$fundo, alpha = 0.88)
      }

      ggplot2::ggplot(df, ggplot2::aes(x = diff, fill = extremo)) +
        camada_dist +
        ggplot2::geom_vline(
          xintercept = c(-corte, corte),
          colour = pal$referencia, linetype = "dashed", linewidth = 0.95
        ) +
        ggplot2::scale_fill_manual(values = c(centro = pal$neutro, cauda = pal$destaque)) +
        ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
        ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
        ggplot2::labs(
          title = sprintf(
            tr("Observado = %s | valor-p permutação = %s", "Observed = %s | permutation p-value = %s"),
            fmt_sinal(s$diff_obs, 2), fmt_valor_p(s$p_perm, 4)
          ),
          subtitle = if (s$exato) {
            sprintf(
              tr("Todas as %s atribuições C(%d, %d) enumeradas exatamente", "All %s assignments C(%d, %d) enumerated exactly"),
              fmt_num(s$n_particoes, 0), length(s$x) + length(s$y), length(s$x)
            )
          } else {
            sprintf(
              tr("B = %s permutações | t de Welch: %s | Wilcoxon: %s", "B = %s permutations | Welch's t: %s | Wilcoxon: %s"),
              fmt_num(s$n_particoes, 0), fmt_rot_p(s$p_t_we, 4), fmt_rot_p(s$p_wilcox, 4)
            )
          },
          x = rot_x,
          y = tr("Partições", "Partitions"),
          caption = com_cores(
            tr("Barras {destaque_f_pl} e tracejado {referencia}: |T*| ≥ |observado|", "{Destaque} bars and {referencia} dashed lines: |T*| ≥ |observed|"),
            modo()
          )
        ) +
        tema_grafico(modo())
    }, alt = shiny::reactive({
      s <- sim()
      sprintf(
        tr(
          "Distribuição de permutação (%d partições) com estatística observada %s e valor-p %s.",
          "Permutation distribution (%d partitions) with observed statistic %s and p-value %s."
        ),
        s$n_particoes, fmt_sinal(s$diff_obs, 2), fmt_valor_p(s$p_perm, 4)
      )
    }))

    output$tabela_perm <- shiny::renderUI({
      s <- sim()
      rot_perm <- if (s$exato) {
        sprintf(tr("Permutação exata (%s, %d)", "Exact permutation (%s, %d)"), nome_estat_curto(s$estat), s$n_particoes)
      } else {
        sprintf(tr("Permutação (%s, B = %s)", "Permutation (%s, B = %s)"), nome_estat_curto(s$estat), fmt_num(s$n_particoes, 0))
      }

      df <- data.frame(
        Teste = c(
          rot_perm,
          tr("t de Welch (variâncias livres)", "Welch's t (separate variances)"),
          tr("t combinado (variâncias iguais)", "Pooled t (equal variances)"),
          "Wilcoxon / Mann-Whitney"
        ),
        ValorP = c(
          fmt_valor_p(s$p_perm, 4),
          fmt_valor_p(s$p_t_we, 4),
          fmt_valor_p(s$p_t_eq, 4),
          fmt_valor_p(s$p_wilcox, 4)
        ),
        stringsAsFactors = FALSE
      )
      names(df) <- c(tr("Teste na amostra atual", "Test on current sample"), tr("Valor-p (bilateral)", "p-value (two-sided)"))
      tabela_html(df, c("", "num"))
    })

    output$bloco_poder_mc <- shiny::renderUI({
      pm <- poder_mc()
      if (is.null(pm)) {
        return(shiny::tagList(
          shiny::hr(),
          shiny::p(
            class = "mb-0 small",
            tr(
              "Troque a estatística T acima para verificar como a diferença de médias, de medianas e de postos médios avaliam exatamente os mesmos dados sem depender de normalidade.",
              "Switch statistic T above to see how mean, median and mean-rank differences evaluate the exact same dataset without assuming normality."
            )
          )
        ))
      }

      rot_col <- if (pm$sob_h0) {
        sprintf(tr("Rejeição sob H₀ (alvo %s)", "Rejection under H₀ (target %s)"), fmt_pct(pm$alpha, 0))
      } else {
        sprintf(tr("Poder em %d estudos", "Power across %d studies"), pm$r_estudos)
      }

      df_p <- data.frame(
        Metodo = c(
          tr("Permutação (média)", "Permutation (mean)"),
          tr("Permutação (mediana)", "Permutation (median)"),
          tr("t de Welch", "Welch's t"),
          tr("t combinado", "Pooled t"),
          "Wilcoxon / Mann-Whitney"
        ),
        Taxa = c(
          fmt_pct(pm$taxa_perm_media, 1),
          fmt_pct(pm$taxa_perm_mediana, 1),
          fmt_pct(pm$taxa_welch, 1),
          fmt_pct(pm$taxa_pooled, 1),
          fmt_pct(pm$taxa_wilcox, 1)
        ),
        stringsAsFactors = FALSE
      )
      names(df_p) <- c(tr("Desempenho no cenário simulado", "Simulated-scenario performance"), rot_col)

      shiny::tagList(
        shiny::hr(),
        tabela_html(df_p, c("", "num"))
      )
    })
  })
}
