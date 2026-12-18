# =============================================================================
# Script:  mod_passos_valor_p.R (Aba 1: Hipóteses, região crítica e valor-p)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-03
#
# Entrada:
#   - Preset dos livros ou valores livres para média (Z ou t), proporção (Z e
#     binomial exato) ou variância normal (qui-quadrado), alternativa e nível α
# Saída:
#   - Distribuição sob H₀ com região crítica e estatística observada, resumo dos
#     cinco passos, valor-p e intervalo de confiança correspondente (1 − α)
# =============================================================================

texto_passos_valor_p <- function() {
  tr(
    shiny::withMathJax(
      shiny::p(
        "Um teste de hipóteses avalia uma afirmação sobre um parâmetro populacional pela via indireta da prova por",
        "contradição: presume-se verdadeira a hipótese nula \\(H_0\\) e mede-se quão improvável seria a amostra",
        "observada sob essa presunção (Morettin e Bussab, seções 12.1 e 12.3; Agresti e Finlay, seção 6.1, pp. 144–146).",
        "Morettin e Bussab (seção 12.4) organizam a abordagem clássica de Neyman e Pearson em cinco passos — fixar",
        "\\(H_0\\) e \\(H_1\\), escolher a estatística e sua distribuição sob \\(H_0\\), fixar \\(\\alpha\\) para",
        "construir a região crítica \\(RC\\), calcular o valor amostral e decidir —, ao passo que Agresti e Finlay",
        "(seção 6.4, p. 162; Tabelas 6.1 e 6.7) combinam essa abordagem com a de Fisher e tratam o valor-p (denotado",
        "\\(\\hat{\\alpha}\\) em Morettin e Bussab, seção 12.8, e \\(P\\) em Agresti e Finlay) como o menor nível",
        "\\(\\alpha\\) no qual \\(H_0\\) seria rejeitada (Agresti e Finlay, seção 6.2, Exemplo 6.5, p. 154; Wooldridge,",
        "seção 4.2, p. 133, e apêndice C.6)."
      ),
      shiny::p(
        "Nos testes de média e proporção, a estatística mede a distância entre estimativa e valor nulo em unidades de",
        "erro padrão. Para a média, usa-se \\(Z = (\\bar{X} - \\mu_0)/(\\sigma/\\sqrt{n})\\) quando \\(\\sigma\\) é",
        "conhecido (Morettin e Bussab, seção 12.5, Exemplo 12.2) e \\(T = (\\bar{X} - \\mu_0)/(S/\\sqrt{n}) \\sim t_{n-1}\\)",
        "quando \\(\\sigma\\) é estimado por \\(S\\) (Morettin e Bussab, seção 12.10, eq. 12.10 e Exemplo 12.10; Agresti e",
        "Finlay, seção 6.2), caso que também coincide com o teste da razão de verossimilhanças (Casella e Berger,",
        "Exemplos 8.2.6, 8.2.8 e 8.3.28–8.3.29). Na proporção, porém, o denominador usa \\(\\text{ep}_0 = \\sqrt{p_0(1 - p_0)/n}\\) e",
        "não o erro padrão estimado com \\(\\hat{p}\\), uma vez que a distribuição nula impõe \\(p = p_0\\) (Morettin",
        "e Bussab, seção 12.6, Exemplo 12.3; Agresti e Finlay, seção 6.3, p. 158). Quando \\(np_0 < 10\\) ou",
        "\\(n(1 - p_0) < 10\\), a aproximação normal perde validade e recorre-se à soma direta da distribuição binomial",
        "(Agresti e Finlay, seção 6.7, Exemplo 6.10). Já para a variância de uma população normal, o pivô",
        "\\(\\chi^2 = (n - 1)S^2/\\sigma_0^2 \\sim \\chi^2_{n-1}\\) produz cortes assimétricos nas duas caudas",
        "(Morettin e Bussab, seção 12.9, Corolário 12.1 e Exemplo 12.8)."
      ),
      shiny::p(
        "Casella e Berger (seção 9.2.1, Teorema 9.2.2) mostram que inverter a região de não rejeição de um teste de",
        "nível \\(\\alpha\\) gera um conjunto de confiança \\(1 - \\alpha\\): rejeitar \\(H_0: \\theta = \\theta_0\\)",
        "contra \\(H_1: \\theta \\neq \\theta_0\\) equivale a \\(\\theta_0\\) cair fora do intervalo correspondente",
        "(Agresti e Finlay, seção 6.4, pp. 161–162; Wooldridge, seção 4.3, p. 139, e apêndice C.6). Num teste",
        "unilateral, o dual deixa de ser o intervalo bilateral e passa a ser um limite de confiança unilateral (linha",
        "6b da tabela); por isso, o IC bilateral aparece ali só como referência. Na proporção, a",
        "inversão do teste \\(Z\\) com \\(\\text{ep}_0\\) (teste escore) produz o intervalo de escore, conhecido como de",
        "Wilson (Casella e Berger, Exemplos 10.4.2 e 10.4.6),",
        "enquanto o intervalo de Wald substitui \\(p_0\\) por \\(\\hat{p}\\) no erro padrão. Além disso, o intervalo de",
        "confiança protege contra confundir significância estatística com relevância prática: como o erro padrão encolhe",
        "a \\(1/\\sqrt{n}\\), amostras muito grandes geram valores-p minúsculos mesmo para desvios triviais (Agresti e",
        "Finlay, seção 6.3, p. 159, a partir do Exemplo 6.6, e seção 6.5, Exemplo 6.7, p. 163; Wooldridge, seção 4.2, Exemplo 4.6, e apêndice C.6, Exemplo C.9)."
      ),
      shiny::p(
        class = "mb-0",
        shiny::strong("Experimente:"),
        " alterne do Exemplo 6.2 de Agresti e Finlay (\\(n = 186\\), \\(\\bar{y} = 4{,}075\\), \\(t = 0{,}68\\),",
        "valor-p \\(= 0{,}4996\\)) para o Exemplo 6.7 (\\(n = 1.331\\), \\(\\bar{y} = 4{,}12\\), \\(t = 3{,}17\\),",
        "valor-p \\(= 0{,}0015\\)) e repare que o IC 95% \\([4{,}046;\\,4{,}194]\\) continua colado no ponto moderado",
        "\\(4{,}0\\). Depois abra o Exemplo 6.10 (\\(y = 1\\) em \\(n = 10\\)) para comparar o valor-p binomial exato",
        "(\\(0{,}0107\\)) com a subestimação da curva normal (\\(0{,}0057\\))."
      )
    ),
    shiny::withMathJax(
      shiny::p(
        "A hypothesis test evaluates a claim about a population parameter indirectly via proof by contradiction: the",
        "null hypothesis \\(H_0\\) is presumed true and we measure how unlikely the observed sample would be under that",
        "presumption (Morettin and Bussab, sections 12.1 and 12.3; Agresti and Finlay, section 6.1, pp. 144–146).",
        "Morettin and Bussab (section 12.4) organize the classic Neyman-Pearson approach into five steps — set",
        "\\(H_0\\) and \\(H_1\\), pick the test statistic and its null distribution, fix \\(\\alpha\\) to build the",
        "critical region \\(CR\\), compute the sample statistic and decide — whereas Agresti and Finlay (section 6.4,",
        "p. 162; Tables 6.1 and 6.7) merge it with Fisher's approach, treating the p-value (written \\(\\hat{\\alpha}\\) in",
        "Morettin and Bussab, section 12.8, and \\(P\\) in Agresti and Finlay) as the smallest \\(\\alpha\\) level at",
        "which \\(H_0\\) would be rejected (Agresti and Finlay, section 6.2, Example 6.5, p. 154; Wooldridge, section 4.2,",
        "p. 133, and appendix C.6)."
      ),
      shiny::p(
        "For means and proportions, the test statistic measures the gap between point estimate and null value in",
        "standard-error units. For a mean, \\(Z = (\\bar{X} - \\mu_0)/(\\sigma/\\sqrt{n})\\) applies when \\(\\sigma\\)",
        "is known (Morettin and Bussab, section 12.5, Example 12.2) and \\(T = (\\bar{X} - \\mu_0)/(S/\\sqrt{n}) \\sim t_{n-1}\\)",
        "when \\(\\sigma\\) is estimated by \\(S\\) (Morettin and Bussab, section 12.10, eq. 12.10 and Example 12.10;",
        "Agresti and Finlay, section 6.2), which also matches the likelihood ratio test (Casella and Berger, Examples",
        "8.2.6, 8.2.8 and 8.3.28–8.3.29). For a proportion, however, the denominator uses \\(\\text{se}_0 = \\sqrt{p_0(1 - p_0)/n}\\)",
        "rather than the \\(\\hat{p}\\)-based standard error, given that the null distribution enforces \\(p = p_0\\)",
        "(Morettin and Bussab, section 12.6, Example 12.3; Agresti and Finlay, section 6.3, p. 158). Whenever",
        "\\(np_0 < 10\\) or \\(n(1 - p_0) < 10\\), the normal approximation breaks down and exact binomial tail",
        "probabilities should be summed directly (Agresti and Finlay, section 6.7, Example 6.10). For the variance of",
        "a normal population, \\(\\chi^2 = (n - 1)S^2/\\sigma_0^2 \\sim \\chi^2_{n-1}\\) yields asymmetric two-tailed",
        "cutoffs (Morettin and Bussab, section 12.9, Corollary 12.1 and Example 12.8)."
      ),
      shiny::p(
        "Casella and Berger (section 9.2.1, Theorem 9.2.2) prove that inverting the acceptance region of a level-\\(\\alpha\\)",
        "test produces a \\(1 - \\alpha\\) confidence set: rejecting \\(H_0: \\theta = \\theta_0\\) against",
        "\\(H_1: \\theta \\neq \\theta_0\\) is equivalent to \\(\\theta_0\\) falling outside the corresponding interval",
        "(Agresti and Finlay, section 6.4, pp. 161–162; Wooldridge, section 4.3, p. 139, and appendix C.6). For a",
        "one-sided test, the dual is no longer the two-sided interval but a one-sided confidence bound (row 6b of the",
        "table); the two-sided CI is therefore shown there for reference only. For a",
        "proportion, inverting the \\(Z\\) test built on \\(\\text{se}_0\\) (the score test) yields the score interval,",
        "known as Wilson's (Casella and Berger, Examples 10.4.2 and 10.4.6), whereas the Wald interval replaces \\(p_0\\) with \\(\\hat{p}\\) in the standard error. Pairing tests",
        "with confidence intervals also prevents mistaking statistical significance for practical importance: since the",
        "standard error shrinks at rate \\(1/\\sqrt{n}\\), large samples produce tiny p-values even for trivial",
        "departures (Agresti and Finlay, section 6.3, p. 159, building on Example 6.6, and section 6.5, Example 6.7,",
        "p. 163; Wooldridge, section 4.2, Example 4.6, and",
        "appendix C.6, Example C.9)."
      ),
      shiny::p(
        class = "mb-0",
        shiny::strong("Try it:"),
        " switch from Agresti and Finlay's Example 6.2 (\\(n = 186\\), \\(\\bar{y} = 4.075\\), \\(t = 0.68\\),",
        "p-value \\(= 0.4996\\)) to Example 6.7 (\\(n = 1{,}331\\), \\(\\bar{y} = 4.12\\), \\(t = 3.17\\),",
        "p-value \\(= 0.0015\\)) and notice that the 95% CI \\([4.046,\\,4.194]\\) stays right next to the moderate",
        "midpoint \\(4.0\\). Next, open Example 6.10 (\\(y = 1\\) out of \\(n = 10\\)) to compare the exact binomial",
        "p-value (\\(0.0107\\)) against the normal approximation's underestimate (\\(0.0057\\))."
      )
    )
  )
}

cuidados_passos_valor_p <- function() {
  tr(
    list(
      "Não rejeitar H₀ não é provar H₀" = paste(
        "quando valor-p > α, H₀ é apenas um dos muitos valores plausíveis dentro do intervalo de confiança; por isso,",
        "Agresti e Finlay (seção 6.3, pp. 158–159), Wooldridge (seção 4.2, p. 135) e Morettin e Bussab (seção 12.10, p. 357)",
        "recomendam dizer \"não rejeitar H₀\" em vez de \"aceitar H₀\" (Casella e Berger, seção 8.1, registram essa",
        "distinção, mas tratam o teste como escolha entre duas ações e mantêm \"aceitar H₀\" ao longo do texto)."
      ),
      "Hipóteses sobre parâmetros e antes dos dados" = paste(
        "H₀ e H₁ referem-se sempre a parâmetros (μ, p, σ²), nunca a estatísticas amostrais como x̄; além disso, escolher",
        "alternativa unilateral depois de olhar o sinal da amostra corta o valor-p pela metade artificialmente",
        "(Morettin e Bussab, Exemplo 12.3, p. 342; Agresti e Finlay, seção 6.2, p. 153; Wooldridge, seção 4.2, p. 128)."
      ),
      "Valor-p não é P(H₀ | dados)" = paste(
        "o valor-p calcula P(estatística tão ou mais extrema | H₀), tratando o parâmetro como fixo; no problema bilateral,",
        "Berger e Sellke (1987) mostram que um valor-p perto de 0,05 pode coexistir com probabilidade a posteriori de H₀",
        "bem mais alta (Casella e Berger, seção 8.2.2 e Miscellanea 8.5.3; Agresti e Finlay, seção 6.5, p. 165)."
      ),
      "Dobrar a cauda em distribuições assimétricas ou discretas" = paste(
        "na qui-quadrado e na binomial com p₀ ≠ 0,50, dobrar a menor cauda é uma convenção simples, que Morettin e",
        "Bussab (seção 12.8, pp. 349–350) só consideram razoável quando a distribuição sob H₀ é simétrica (alternativa",
        "no Problema 12.40); Agresti e Finlay (seção 6.7, p. 172) a aplicam só com π₀ = 0,50, caso simétrico. Ela pode",
        "diferir de somar todas as probabilidades ≤ P(y observado), critério usado por stats::binom.test()."
      )
    ),
    list(
      "Failing to reject H₀ does not prove H₀" = paste(
        "when p-value > α, H₀ is merely one of many plausible values inside the confidence interval; Agresti and Finlay",
        "(section 6.3, pp. 158–159), Wooldridge (section 4.2, p. 135) and Morettin and Bussab (section 12.10, p. 357)",
        "therefore say \"do not reject H₀\" rather than \"accept H₀\" (Casella and Berger, section 8.1, note this",
        "distinction but treat a test as a choice between two actions and keep \"accept H₀\" throughout)."
      ),
      "Hypotheses on parameters and set before seeing data" = paste(
        "H₀ and H₁ always concern population parameters (μ, p, σ²), never sample statistics such as x̄; moreover,",
        "picking a one-sided alternative after seeing the sample sign artificially halves the p-value (Morettin and",
        "Bussab, Example 12.3, p. 342; Agresti and Finlay, section 6.2, p. 153; Wooldridge, section 4.2, p. 128)."
      ),
      "The p-value is not P(H₀ | data)" = paste(
        "the p-value computes P(statistic as or more extreme | H₀) under a fixed parameter; in two-sided point-null",
        "testing, Berger and Sellke (1987) show that p ≈ 0.05 can correspond to a much larger posterior probability",
        "for H₀ (Casella and Berger, section 8.2.2 and Miscellanea 8.5.3; Agresti and Finlay, section 6.5, p. 165)."
      ),
      "Doubling the tail in skewed or discrete distributions" = paste(
        "under chi-squared or a binomial with p₀ ≠ 0.50, doubling the smaller tail is a convenient convention, which",
        "Morettin and Bussab (section 12.8, pp. 349–350) deem reasonable only when the null distribution is symmetric",
        "(alternative in Problem 12.40); Agresti and Finlay (section 6.7, p. 172) apply it only with π₀ = 0.50, the",
        "symmetric case. It can differ from summing all outcomes with probability ≤ P(observed y), the rule used by",
        "stats::binom.test()."
      )
    )
  )
}

mod_passos_valor_p_ui <- function(id) {
  ns <- shiny::NS(id)
  pr_lista <- presets_passos_teste()
  escolhas_pr <- stats::setNames(names(pr_lista), purrr::map_chr(pr_lista, "rotulo"))

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 340,
      shiny::selectInput(ns("preset_t"), tr("Exemplo dos livros", "Textbook example"), choices = escolhas_pr, selected = "mb_12_2"),
      shiny::uiOutput(ns("nota_preset_t")),
      shiny::selectInput(
        ns("tipo_t"),
        tr("Família do teste", "Test family"),
        choices = stats::setNames(
          c("media_z", "media_t", "prop", "var_qui2"),
          c(
            tr("Média (σ conhecido, Z)", "Mean (known σ, Z)"),
            tr("Média (σ desconhecido, t)", "Mean (unknown σ, t)"),
            tr("Proporção (Z e binomial exato)", "Proportion (Z and exact binomial)"),
            tr("Variância normal (qui-quadrado)", "Normal variance (chi-squared)")
          )
        ),
        selected = "media_z"
      ),
      shiny::radioButtons(
        ns("alt"),
        tr("Hipótese alternativa H₁", "Alternative hypothesis H₁"),
        choices = stats::setNames(
          c("bilateral", "maior", "menor"),
          c(
            tr("≠ (bilateral)", "≠ (two-sided)"),
            tr("> (à direita)", "> (right-tailed)"),
            tr("< (à esquerda)", "< (left-tailed)")
          )
        ),
        selected = "bilateral",
        inline = TRUE
      ),
      shiny::conditionalPanel(
        condition = "input.tipo_t == 'media_z' || input.tipo_t == 'media_t'",
        ns = ns,
        bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::numericInput(ns("xbar_obs"), tr("Média amostral x̄", "Sample mean x̄"), value = 492, step = 0.5),
          shiny::numericInput(ns("mu0_val"), tr("Valor nulo μ₀", "Null value μ₀"), value = 500, step = 0.5)
        ),
        bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::numericInput(ns("disp_val"), tr("Desvio (σ ou S)", "SD (σ or S)"), value = 20, min = 0.01, step = 0.5),
          shiny::numericInput(ns("n_media"), tr("Amostra n", "Sample n"), value = 16, min = 2, max = 50000, step = 1)
        )
      ),
      shiny::conditionalPanel(
        condition = "input.tipo_t == 'prop'",
        ns = ns,
        bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::numericInput(ns("y_prop"), tr("Sucessos y", "Successes y"), value = 104, min = 0, max = 50000, step = 1),
          shiny::numericInput(ns("n_prop"), tr("Amostra n", "Sample n"), value = 200, min = 1, max = 50000, step = 1)
        ),
        shiny::numericInput(ns("p0_val"), tr("Proporção sob H₀ (p₀ ou π₀)", "Null proportion H₀ (p₀ or π₀)"), value = 0.60, min = 0.01, max = 0.99, step = 0.01)
      ),
      shiny::conditionalPanel(
        condition = "input.tipo_t == 'var_qui2'",
        ns = ns,
        bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::numericInput(ns("s2_obs"), tr("Variância amostral S²", "Sample variance S²"), value = 169, min = 0.01, step = 1),
          shiny::numericInput(ns("sigma2_0"), tr("Variância nula σ₀²", "Null variance σ₀²"), value = 100, min = 0.01, step = 1)
        ),
        shiny::numericInput(ns("n_var"), tr("Amostra n", "Sample n"), value = 16, min = 2, max = 5000, step = 1)
      ),
      shiny::sliderInput(ns("alpha_t"), tr("Nível de significância α", "Significance level α"), min = 0.01, max = 0.10, value = 0.01, step = 0.01)
    ),
    bslib::layout_columns(
      fill = FALSE,
      bslib::value_box(
        title = shiny::textOutput(ns("vb_stat_titulo")),
        value = shiny::textOutput(ns("vb_stat")),
        shiny::textOutput(ns("vb_stat_sub")),
        theme = "primary"
      ),
      bslib::value_box(
        title = tr("Valor-p (nível descritivo)", "p-value (descriptive level)"),
        value = shiny::textOutput(ns("vb_pval")),
        shiny::textOutput(ns("vb_pval_sub")),
        theme = "info"
      ),
      bslib::value_box(
        title = shiny::textOutput(ns("vb_dec_titulo")),
        value = shiny::textOutput(ns("vb_dec")),
        shiny::textOutput(ns("vb_dec_sub")),
        theme = NULL
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(tr("Distribuição da estatística sob H₀, região crítica e valor observado", "Null distribution, critical region and observed statistic")),
        bslib::card_body(shiny::plotOutput(ns("grafico_h0"), height = "370px"))
      ),
      bslib::card(
        bslib::card_header(tr("Resumo dos 5 passos, valor-p e IC correspondente", "5-step summary, p-value and matching CI")),
        bslib::card_body(
          shiny::uiOutput(ns("tabela_teste")),
          shiny::hr(),
          shiny::uiOutput(ns("decisao_teste"))
        )
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(texto_passos_valor_p())
      ),
      cartao_cuidados(tr("Cuidados", "Watch out"), cuidados_passos_valor_p())
    )
  )
}

mod_passos_valor_p_server <- function(id, modo = shiny::reactive("light")) {
  shiny::moduleServer(id, function(input, output, session) {
    aplicar_preset_t <- function(chave) {
      pr_all <- presets_passos_teste()
      if (identical(chave, "livre") || is.null(pr_all[[chave]])) return(invisible(NULL))
      pr <- pr_all[[chave]]
      shiny::updateSelectInput(session, "tipo_t", selected = pr$tipo)
      shiny::updateRadioButtons(session, "alt", selected = pr$alt)
      shiny::updateSliderInput(session, "alpha_t", value = pr$alpha)
      shiny::updateNumericInput(session, "xbar_obs", value = pr$xbar)
      shiny::updateNumericInput(session, "mu0_val", value = pr$mu0)
      shiny::updateNumericInput(session, "disp_val", value = pr$disp)
      shiny::updateNumericInput(session, "n_media", value = pr$n_media)
      shiny::updateNumericInput(session, "y_prop", value = pr$y_prop)
      shiny::updateNumericInput(session, "n_prop", value = pr$n_prop)
      shiny::updateNumericInput(session, "p0_val", value = pr$p0)
      shiny::updateNumericInput(session, "s2_obs", value = pr$s2_obs)
      shiny::updateNumericInput(session, "sigma2_0", value = pr$sigma2_0)
      shiny::updateNumericInput(session, "n_var", value = pr$n_var)
    }

    shiny::observeEvent(input$preset_t, ignoreInit = TRUE, {
      shiny::req(input$preset_t)
      aplicar_preset_t(input$preset_t)
    })

    shiny::observeEvent(input$restaurar_preset_t, {
      shiny::req(input$preset_t)
      aplicar_preset_t(input$preset_t)
    })

    preset_t_intacto <- function(pr) {
      base_ok <- identical(input$tipo_t, pr$tipo) &&
        identical(input$alt, pr$alt) &&
        isTRUE(abs(input$alpha_t - pr$alpha) < 1e-6)
      if (!base_ok) return(FALSE)

      if (pr$tipo %in% c("media_z", "media_t")) {
        isTRUE(abs(input$xbar_obs - pr$xbar) < 1e-6) &&
          isTRUE(abs(input$mu0_val - pr$mu0) < 1e-6) &&
          isTRUE(abs(input$disp_val - pr$disp) < 1e-6) &&
          isTRUE(input$n_media == pr$n_media)
      } else if (identical(pr$tipo, "prop")) {
        isTRUE(input$y_prop == pr$y_prop) &&
          isTRUE(input$n_prop == pr$n_prop) &&
          isTRUE(abs(input$p0_val - pr$p0) < 1e-6)
      } else {
        isTRUE(abs(input$s2_obs - pr$s2_obs) < 1e-6) &&
          isTRUE(abs(input$sigma2_0 - pr$sigma2_0) < 1e-6) &&
          isTRUE(input$n_var == pr$n_var)
      }
    }

    output$nota_preset_t <- shiny::renderUI({
      shiny::req(input$preset_t)
      if (identical(input$preset_t, "livre")) return(NULL)
      pr <- presets_passos_teste()[[input$preset_t]]
      if (is.null(pr)) return(NULL)
      if (!preset_t_intacto(pr)) {
        return(shiny::p(
          class = "small text-muted mb-2",
          tr("Parâmetros alterados em relação ao exemplo. ", "Parameters changed from the textbook example. "),
          shiny::actionLink(session$ns("restaurar_preset_t"), tr("Restaurar exemplo", "Restore example"))
        ))
      }
      shiny::p(class = "small text-muted mb-2", pr$nota)
    })

    res <- shiny::reactive({
      shiny::req(input$tipo_t, input$alt, is.finite(input$alpha_t))

      if (input$tipo_t %in% c("media_z", "media_t")) {
        min_n <- if (identical(input$tipo_t, "media_t")) 2L else 1L
        shiny::validate(
          shiny::need(
            !is.null(input$xbar_obs) && is.finite(input$xbar_obs) &&
              !is.null(input$mu0_val) && is.finite(input$mu0_val),
            tr("Informe valores numéricos para x̄ e μ₀.", "Enter numeric values for x̄ and μ₀.")
          ),
          shiny::need(
            !is.null(input$disp_val) && is.finite(input$disp_val) && input$disp_val > 0,
            tr("Informe um desvio padrão maior que zero.", "Enter a standard deviation greater than zero.")
          ),
          shiny::need(
            !is.null(input$n_media) && is.finite(input$n_media) && input$n_media >= min_n,
            sprintf(tr("Informe um tamanho amostral n ≥ %d.", "Enter a sample size n ≥ %d."), min_n)
          )
        )
        return(calcular_teste_hipotese(
          tipo = input$tipo_t, est_obs = input$xbar_obs, h0_val = input$mu0_val,
          disp = input$disp_val, n = input$n_media, alt = input$alt, alpha = input$alpha_t
        ))
      }

      if (identical(input$tipo_t, "prop")) {
        shiny::validate(
          shiny::need(
            !is.null(input$n_prop) && is.finite(input$n_prop) && input$n_prop >= 1,
            tr("Informe um tamanho amostral n ≥ 1.", "Enter a sample size n ≥ 1.")
          ),
          shiny::need(
            !is.null(input$y_prop) && is.finite(input$y_prop) && input$y_prop >= 0 && input$y_prop <= input$n_prop,
            tr("Informe sucessos y entre 0 e n.", "Enter successes y between 0 and n.")
          ),
          shiny::need(
            !is.null(input$p0_val) && is.finite(input$p0_val) && input$p0_val > 0 && input$p0_val < 1,
            tr("Informe p₀ estritamente entre 0 e 1.", "Enter p₀ strictly between 0 and 1.")
          )
        )
        return(calcular_teste_hipotese(
          tipo = "prop", est_obs = input$y_prop / input$n_prop, h0_val = input$p0_val,
          n = input$n_prop, alt = input$alt, alpha = input$alpha_t, y_prop = input$y_prop
        ))
      }

      shiny::validate(
        shiny::need(
          !is.null(input$s2_obs) && is.finite(input$s2_obs) && input$s2_obs > 0 &&
            !is.null(input$sigma2_0) && is.finite(input$sigma2_0) && input$sigma2_0 > 0,
          tr("Informe variâncias S² e σ₀² maiores que zero.", "Enter variances S² and σ₀² greater than zero.")
        ),
        shiny::need(
          !is.null(input$n_var) && is.finite(input$n_var) && input$n_var >= 2,
          tr("Informe um tamanho amostral n ≥ 2.", "Enter a sample size n ≥ 2.")
        )
      )
      calcular_teste_hipotese(
        tipo = "var_qui2", est_obs = input$s2_obs, h0_val = input$sigma2_0,
        n = input$n_var, alt = input$alt, alpha = input$alpha_t
      )
    })

    fmt_rc_escala <- function(v_crit, simetrica = TRUE, dig = 3) {
      if (all(!is.na(v_crit))) {
        if (simetrica && abs(v_crit[1] + v_crit[2]) < 1e-8) {
          sprintf("|stat| ≥ %s", fmt_num(v_crit[2], dig))
        } else {
          sprintf("≤ %s %s ≥ %s", fmt_num(v_crit[1], dig), tr("ou", "or"), fmt_num(v_crit[2], dig))
        }
      } else if (!is.na(v_crit[2])) {
        sprintf("≥ %s", fmt_num(v_crit[2], dig))
      } else {
        sprintf("≤ %s", fmt_num(v_crit[1], dig))
      }
    }

    output$vb_stat_titulo <- shiny::renderText({
      r <- res()
      switch(
        r$tipo,
        media_z = tr("Estatística observada Z₀", "Observed statistic Z₀"),
        media_t = sprintf(tr("Estatística observada T₀ (gl = %d)", "Observed statistic T₀ (df = %d)"), r$gl),
        prop = tr("Estatística observada Z₀ (proporção)", "Observed statistic Z₀ (proportion)"),
        var_qui2 = sprintf(tr("Estatística χ₀² (gl = %d)", "Observed χ₀² (df = %d)"), r$gl)
      )
    })

    output$vb_stat <- shiny::renderText(fmt_num(res()$stat, 3))

    output$vb_stat_sub <- shiny::renderText({
      r <- res()
      rc_txt <- fmt_rc_escala(r$crit, simetrica = !identical(r$tipo, "var_qui2"), dig = 3)
      if (identical(r$tipo, "var_qui2")) {
        sprintf(tr("RC: %s", "CR: %s"), rc_txt)
      } else {
        sprintf(tr("ep = %s | RC: %s", "se = %s | CR: %s"), fmt_num(r$ep, 4), rc_txt)
      }
    })

    output$vb_pval <- shiny::renderText(fmt_valor_p(res()$valor_p, 4))

    output$vb_pval_sub <- shiny::renderText({
      r <- res()
      if (identical(r$tipo, "prop")) {
        aviso <- if (r$regra_10) tr("np₀ ≥ 10 atendida", "np₀ ≥ 10 met") else tr("use binomial!", "use binomial!")
        sprintf(tr("Binomial exato: %s (%s)", "Exact binomial: %s (%s)"), fmt_valor_p(r$valor_p_binom, 4), aviso)
      } else {
        sprintf(tr("Nível fixado: α = %s", "Preset level: α = %s"), fmt_pct(r$alpha, 0))
      }
    })

    output$vb_dec_titulo <- shiny::renderText({
      sprintf(tr("Decisão (α = %s)", "Decision (α = %s)"), fmt_pct(res()$alpha, 0))
    })

    output$vb_dec <- shiny::renderText({
      if (res()$rejeita) tr("Rejeitar H₀", "Reject H₀") else tr("Não rejeitar H₀", "Do not reject H₀")
    })

    output$vb_dec_sub <- shiny::renderText({
      r <- res()
      if (r$usa_binom) {
        return(sprintf(
          tr("Pelo binomial exato (contagem esperada < 10); o Z normal %s", "By the exact binomial (expected count < 10); normal Z would %s"),
          if (r$rejeita_normal) tr("rejeitaria", "reject") else tr("não rejeitaria", "not reject")
        ))
      }
      dig_ic <- if (identical(r$tipo, "prop")) 3 else 2
      rot_ic <- if (identical(r$tipo, "prop")) tr("IC Wilson", "Wilson CI") else tr("IC", "CI")
      sprintf("%s %s: %s", rot_ic, fmt_pct(1 - r$alpha, 0), fmt_ic(r$ic_bilateral[1], r$ic_bilateral[2], dig_ic))
    })

    output$grafico_h0 <- shiny::renderPlot({
      r <- res()
      pal <- paleta_modo(modo())

      if (identical(r$tipo, "var_qui2")) {
        lim_dir <- max(stats::qchisq(0.998, df = r$gl), r$stat * 1.08, r$crit[2] * 1.12, na.rm = TRUE)
        xs <- seq(0.001, lim_dir, length.out = 450L)
        ys <- stats::dchisq(xs, df = r$gl)
        df <- data.frame(x = xs, y = ys)
        stat_plot <- r$stat
        fora_janela <- FALSE
        rot_x <- sprintf("χ²(%d)", r$gl)
      } else {
        teto <- min(5.5, max(4.2, abs(r$stat) * 1.12, max(abs(r$crit), na.rm = TRUE) * 1.18))
        xs <- seq(-teto, teto, length.out = 450L)
        ys <- if (identical(r$tipo, "media_t")) stats::dt(xs, df = r$gl) else stats::dnorm(xs)
        df <- data.frame(x = xs, y = ys)
        fora_janela <- abs(r$stat) > teto
        stat_plot <- min(max(r$stat, -teto * 0.98), teto * 0.98)
        rot_x <- if (identical(r$tipo, "media_t")) sprintf("t(%d)", r$gl) else "Z"
      }

      g <- ggplot2::ggplot(df, ggplot2::aes(x = x, y = y))

      if (!is.na(r$crit[1])) {
        df_esq <- df[df$x <= r$crit[1], , drop = FALSE]
        if (nrow(df_esq) > 1L) {
          g <- g +
            ggplot2::geom_area(data = df_esq, fill = pal$referencia, alpha = 0.35) +
            ggplot2::geom_vline(xintercept = r$crit[1], colour = pal$referencia, linetype = "dotted", linewidth = 0.85)
        }
      }
      if (!is.na(r$crit[2])) {
        df_dir <- df[df$x >= r$crit[2], , drop = FALSE]
        if (nrow(df_dir) > 1L) {
          g <- g +
            ggplot2::geom_area(data = df_dir, fill = pal$referencia, alpha = 0.35) +
            ggplot2::geom_vline(xintercept = r$crit[2], colour = pal$referencia, linetype = "dotted", linewidth = 0.85)
        }
      }

      sub_txt <- if (fora_janela) {
        sprintf(
          tr("Observado fora da janela visual (estatística = %s, marcada na borda)", "Observed value beyond plot window (statistic = %s, clamped to edge)"),
          fmt_num(r$stat, 2)
        )
      } else if (identical(r$tipo, "prop") && !r$regra_10) {
        sprintf(
          tr("Atenção: contagem esperada mínima = %s < 10; prefira o binomial exato (%s)", "Note: minimum expected count = %s < 10; prefer exact binomial (%s)"),
          fmt_num(min(r$np0, r$nq0), 1), fmt_valor_p(r$valor_p_binom, 4)
        )
      } else {
        sprintf(
          tr("Nível nominal α = %s | Decisão: %s", "Nominal level α = %s | Decision: %s"),
          fmt_pct(r$alpha, 0),
          if (r$rejeita) tr("rejeitar H0", "reject H0") else tr("não rejeitar H0", "do not reject H0")
        )
      }

      g +
        ggplot2::geom_line(colour = pal$destaque, linewidth = 1.05) +
        ggplot2::geom_vline(xintercept = stat_plot, colour = pal$linha, linetype = "dashed", linewidth = 1.0) +
        ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
        ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
        ggplot2::labs(
          title = sprintf(
            tr("Estatística = %s | valor-p = %s", "Statistic = %s | p-value = %s"),
            fmt_num(r$stat, 3), fmt_valor_p(r$valor_p, 4)
          ),
          subtitle = sub_txt,
          x = rot_x,
          y = if (identical(idioma, "en")) expression("Density under " * H[0]) else expression("Densidade sob " * H[0]),
          caption = com_cores(
            tr(
              "Área {referencia_f}: região crítica α | Linha tracejada {linha_f}: estatística observada",
              "{Referencia} area: critical region α | {Linha} dashed line: observed statistic"
            ),
            modo()
          )
        ) +
        tema_grafico(modo())
    }, alt = shiny::reactive({
      r <- res()
      nome_teste <- switch(
        r$tipo,
        media_z = tr("Z da média", "Z mean"),
        media_t = tr("t da média", "t mean"),
        prop = tr("Z da proporção", "Z proportion"),
        var_qui2 = tr("qui-quadrado da variância", "chi-squared variance")
      )
      sprintf(
        tr(
          "Distribuição sob H0 para o teste %s com estatística observada %s, valor-p %s e nível %s.",
          "Null distribution for the %s test with observed statistic %s, p-value %s and level %s."
        ),
        nome_teste, fmt_num(r$stat, 3), fmt_valor_p(r$valor_p, 4), fmt_pct(r$alpha, 0)
      )
    }))

    output$tabela_teste <- shiny::renderUI({
      r <- res()
      par_simb <- switch(r$tipo, prop = "p", var_qui2 = "σ²", "μ")
      sinal_alt <- switch(r$alt, bilateral = "≠", maior = ">", menor = "<")
      dig_par <- if (identical(r$tipo, "prop")) 3 else 2

      h_txt <- sprintf(
        "H₀: %s = %s vs. H₁: %s %s %s",
        par_simb, fmt_num(r$h0_val, dig_par),
        par_simb, sinal_alt, fmt_num(r$h0_val, dig_par)
      )
      rc_pad <- fmt_rc_escala(r$crit, simetrica = !identical(r$tipo, "var_qui2"), dig = 3)
      rc_orig <- fmt_rc_escala(r$crit_orig, simetrica = FALSE, dig = dig_par)

      itens <- c(
        tr("1. Hipóteses", "1. Hypotheses"),
        if (identical(r$tipo, "var_qui2")) tr("2. Graus de liberdade (n − 1)", "2. Degrees of freedom (n − 1)") else tr("2. Erro padrão sob H₀", "2. Standard error under H₀"),
        tr("3. Região crítica (estatística)", "3. Critical region (statistic)"),
        tr("3b. Região crítica (escala original)", "3b. Critical region (original scale)"),
        tr("4. Estatística observada", "4. Observed statistic"),
        tr("4b. Valor-p", "4b. p-value")
      )
      vals <- c(
        h_txt,
        if (identical(r$tipo, "var_qui2")) as.character(r$gl) else fmt_num(r$ep, 4),
        rc_pad,
        rc_orig,
        fmt_num(r$stat, 4),
        fmt_valor_p(r$valor_p, 4)
      )

      unilateral <- !identical(r$alt, "bilateral")
      conf_txt <- fmt_pct(1 - r$alpha, 0)

      # Passo 5 de Morettin e Bussab (seção 12.4): a decisão, com a mesma regra da caixa de decisão
      item_decisao <- tr("5. Decisão", "5. Decision")
      val_decisao <- if (r$rejeita) tr("Rejeitar H₀", "Reject H₀") else tr("Não rejeitar H₀", "Do not reject H₀")

      if (identical(r$tipo, "prop")) {
        itens <- c(
          itens,
          if (unilateral) {
            tr("4c. Valor-p binomial exato (uma cauda)", "4c. Exact binomial p-value (one tail)")
          } else {
            tr("4c. Valor-p binomial exato (2 × menor cauda)", "4c. Exact binomial p-value (2 × smaller tail)")
          },
          item_decisao,
          if (unilateral) {
            sprintf(tr("6. IC %s bilateral escore (Wilson) / Wald, só referência", "6. Two-sided %s score (Wilson) / Wald CI, reference only"), conf_txt)
          } else {
            sprintf(tr("6. IC %s escore (Wilson) / Wald", "6. %s score (Wilson) / Wald CI"), conf_txt)
          }
        )
        vals <- c(
          vals,
          fmt_valor_p(r$valor_p_binom, 4),
          val_decisao,
          paste0(fmt_ic(r$ic_bilateral[1], r$ic_bilateral[2], 3), " | ", fmt_ic(r$ic_wald[1], r$ic_wald[2], 3))
        )
      } else if (unilateral) {
        itens <- c(itens, item_decisao, sprintf(tr("6. IC %s bilateral, só referência", "6. Two-sided %s CI, reference only"), conf_txt))
        vals <- c(vals, val_decisao, fmt_ic(r$ic_bilateral[1], r$ic_bilateral[2], dig_par))
      } else {
        itens <- c(itens, item_decisao, sprintf(tr("6. IC %s bilateral correspondente", "6. Matching two-sided %s CI"), conf_txt))
        vals <- c(vals, val_decisao, fmt_ic(r$ic_bilateral[1], r$ic_bilateral[2], dig_par))
      }

      # No teste unilateral, o dual é um limite de confiança unilateral (Casella & Berger, Teorema 9.2.2)
      if (unilateral) {
        lim <- r$limite_unilateral
        lim_txt <- if (identical(r$alt, "maior")) {
          sprintf("%s ≥ %s", par_simb, fmt_num(lim[1], dig_par + 1))
        } else {
          sprintf("%s ≤ %s", par_simb, fmt_num(lim[2], dig_par + 1))
        }
        rot_lim <- if (identical(r$tipo, "prop")) {
          sprintf(tr("6b. Limite unilateral %s (Wilson), dual do teste Z", "6b. One-sided %s bound (Wilson), dual of the Z test"), conf_txt)
        } else {
          sprintf(tr("6b. Limite unilateral %s, dual do teste", "6b. One-sided %s bound, dual of the test"), conf_txt)
        }
        itens <- c(itens, rot_lim)
        vals <- c(vals, lim_txt)
      }

      df <- data.frame(Passo = itens, Valor = vals, stringsAsFactors = FALSE)
      names(df) <- c(tr("Etapa", "Step"), tr("Resultado", "Result"))
      tabela_html(df, c("", "num"))
    })

    output$decisao_teste <- shiny::renderUI({
      r <- res()
      p_ref <- r$valor_p_decisao
      rot_p <- if (r$usa_binom) tr("valor-p binomial exato", "exact binomial p-value") else tr("valor-p", "p-value")

      txt <- if (r$rejeita) {
        sprintf(
          tr(
            "Decisão ao nível α = %s: rejeitar H₀, uma vez que o %s (%s) é menor ou igual a α.",
            "Decision at level α = %s: reject H₀, since the %s (%s) is less than or equal to α."
          ),
          fmt_num(r$alpha, 2), rot_p, fmt_valor_p(p_ref, 4)
        )
      } else {
        sprintf(
          tr(
            "Decisão ao nível α = %s: não rejeitar H₀, uma vez que o %s (%s) supera α; os dados são compatíveis com H₀ e com os demais valores do intervalo de confiança.",
            "Decision at level α = %s: do not reject H₀, since the %s (%s) exceeds α; the sample is compatible with H₀ as well as with the other values inside the confidence interval."
          ),
          fmt_num(r$alpha, 2), rot_p, fmt_valor_p(p_ref, 4)
        )
      }
      shiny::p(class = "mb-0 fw-semibold", txt)
    })
  })
}
