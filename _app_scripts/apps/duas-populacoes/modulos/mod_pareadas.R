# =============================================================================
# Script:  mod_pareadas.R (Aba 2: Amostras pareadas)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-07
#
# Entrada:
#   - Preset (incluindo os 32 pares reais de celular na direção de Agresti &
#     Finlay Exs. 7.5–7.6) ou simulação padronizada reutilizável com δ, ρ, σ e n
# Saída:
#   - Value boxes, gráfico de pares ligados ou distribuição de Dᵢ = Xᵢ − Yᵢ,
#     tabela comparando t pareado, Wilcoxon de postos sinalizados e t
#     independente, além de cartões Entenda e Cuidados
# =============================================================================

texto_pareadas <- function() {
  tr(
    shiny::withMathJax(
      shiny::p(
        "Em amostras dependentes — medidas antes e depois nos mesmos indivíduos, estudos cruzados (", shiny::em("cross-over"), "), pares",
        "naturais ou delineamentos em blocos aleatorizados (", shiny::em("randomized block designs"), ") — cada observação do grupo 1",
        "forma um par com uma observação específica do grupo 2 (Morettin e Bussab, seções 13.1 e 13.4, pp. 364 e 382;",
        "Agresti e Finlay, seções 7.1, 7.4 e 7.5, pp. 184, 193–197 e 199). Tomando as diferenças \\(D_i = X_i - Y_i\\), a",
        "linearidade da esperança garante \\(\\mu_D = \\mu_1 - \\mu_2\\) e reduz a inferência de duas populações a um problema",
        "de uma única amostra: \\(T = \\bar{D}/(S_D/\\sqrt{n}) \\sim t_{n-1}\\) sob normalidade das diferenças (Morettin e",
        "Bussab, seção 13.4.1, eq. 13.29, p. 382), ou o teste dos postos sinalizados de Wilcoxon quando a população das",
        "diferenças não é normal, mas é simétrica (seção 13.4.2, pp. 384–387)."
      ),
      shiny::p(
        "O ganho estatístico do pareamento decorre diretamente da variância de uma combinação linear: enquanto amostras",
        "independentes somam as variâncias marginais, nos pares vale \\(\\text{Var}(X - Y) = \\sigma_X^2 + \\sigma_Y^2 - 2\\rho\\sigma_X\\sigma_Y\\).",
        "Sempre que a correlação intrapar \\(\\rho\\) é positiva — porque quem reage mais devagar sem celular também",
        "tende a reagir mais devagar ao celular —, o termo \\(-2\\rho\\sigma_X\\sigma_Y\\) desconta a parte da variação",
        "entre unidades que se repete nas duas medições e encolhe o erro padrão (Agresti e Finlay, seção 7.4, pp. 196–197: \\(r = 0{,}81\\)",
        "reduz o erro padrão de \\(19{,}73\\) ms, impresso \\(19{,}7\\), para \\(9{,}28\\) ms)."
      ),
      shiny::p(
        "Na linguagem de dados em painel de dois períodos, escreva \\(y_{it} = \\beta_0 + \\delta_0 d2_t + a_i + u_{it}\\),",
        "\\(t = 1, 2\\), em que a condição comparada faz o papel do período \\(d2_t\\) e \\(a_i\\) é o efeito fixo",
        "(", shiny::em("fixed effect"), ") de cada indivíduo, constante entre as duas medições (Wooldridge, seção 13.3, eq. 13.13,",
        "pp. 459–460). Subtraindo uma medição da outra, \\(\\Delta y_i = \\delta_0 + \\Delta u_i\\) (eq. 13.17 sem regressor,",
        "p. 461): \\(a_i\\) desaparece, e \\(\\bar{D}\\) é o estimador de MQO do intercepto \\(\\delta_0\\) dessa equação em",
        "primeiras diferenças. Se \\(a_i\\), \\(u_{i1}\\) e \\(u_{i2}\\) não são correlacionados,",
        "\\(\\text{Cov}(a_i + u_{i1}, a_i + u_{i2}) = \\text{Var}(a_i)\\) (Exploring Further 13.3, p. 460): é essa",
        "heterogeneidade comum que produz a correlação intrapar \\(\\rho > 0\\) que o pareamento aproveita."
      ),
      shiny::p(
        class = "mb-0",
        shiny::strong("Experimente:"),
        " no modo simulado, deslize \\(\\rho\\) de \\(0{,}00\\) até \\(0{,}95\\) sem sortear novos pares e acompanhe",
        "a queda do erro padrão pareado em relação ao independente; depois alterne para a visão das diferenças \\(D_i\\)",
        "no Exemplo 7.5 do celular para ver como o aluno 28 (\\(814\\) e \\(960\\) ms) deixa de ser extremo após subtrair",
        "seu nível basal."
      )
    ),
    shiny::withMathJax(
      shiny::p(
        "In dependent samples — before-and-after measurements on the same subjects, cross-over trials, natural dyads",
        "or randomized block designs — each observation in group 1 is matched to a specific counterpart in group 2",
        "(Morettin and Bussab, sections 13.1 and 13.4, pp. 364 and 382; Agresti and Finlay, sections 7.1, 7.4 and 7.5,",
        "pp. 184, 193–197 and 199). Forming the pair differences \\(D_i = X_i - Y_i\\) uses linearity of expectation",
        "(\\(\\mu_D = \\mu_1 - \\mu_2\\)) to collapse the two-sample comparison into a one-sample problem:",
        "\\(T = \\bar{D}/(S_D/\\sqrt{n}) \\sim t_{n-1}\\) under normal differences (Morettin and Bussab, section 13.4.1,",
        "eq. 13.29, p. 382), or Wilcoxon's signed-rank test when the population of differences is non-normal but",
        "symmetric (section 13.4.2, pp. 384–387)."
      ),
      shiny::p(
        "The precision gain from pairing comes directly from the variance of a difference: whereas independent samples",
        "sum the marginal variances, matched pairs satisfy \\(\\text{Var}(X - Y) = \\sigma_X^2 + \\sigma_Y^2 - 2\\rho\\sigma_X\\sigma_Y\\).",
        "Whenever within-pair correlation \\(\\rho\\) is positive — because slower baseline drivers also tend to react",
        "more slowly while on the phone —, the \\(-2\\rho\\sigma_X\\sigma_Y\\) term discounts the part of between-subject",
        "variation that repeats in both measurements and shrinks the standard error (Agresti and Finlay, section 7.4, pp. 196–197: \\(r = 0.81\\) cuts the",
        "standard error from \\(19.73\\) ms, printed \\(19.7\\), to \\(9.28\\) ms)."
      ),
      shiny::p(
        "In two-period panel language, write \\(y_{it} = \\beta_0 + \\delta_0 d2_t + a_i + u_{it}\\), \\(t = 1, 2\\), where",
        "the compared condition plays the role of the period dummy \\(d2_t\\) and \\(a_i\\) is each unit's time-constant",
        "fixed effect (Wooldridge, section 13.3, eq. 13.13, pp. 459–460). Differencing gives",
        "\\(\\Delta y_i = \\delta_0 + \\Delta u_i\\) (eq. 13.17 with no regressor, p. 461): \\(a_i\\) is differenced away, and",
        "\\(\\bar{D}\\) is the OLS estimator of the intercept \\(\\delta_0\\) in this first-differenced equation. If \\(a_i\\),",
        "\\(u_{i1}\\) and \\(u_{i2}\\) are uncorrelated, \\(\\text{Cov}(a_i + u_{i1}, a_i + u_{i2}) = \\text{Var}(a_i)\\)",
        "(Exploring Further 13.3, p. 460): this shared heterogeneity is what creates the within-pair correlation",
        "\\(\\rho > 0\\) that pairing exploits."
      ),
      shiny::p(
        class = "mb-0",
        shiny::strong("Try it:"),
        " in simulation mode, slide \\(\\rho\\) from \\(0.00\\) up to \\(0.95\\) without drawing new pairs and watch",
        "the paired standard error shrink relative to the independent SE; then switch to the \\(D_i\\) distribution view",
        "in Example 7.5 to see how student 28 (\\(814\\) and \\(960\\) ms) is no longer extreme once their baseline is subtracted."
      )
    )
  )
}

cuidados_pareadas <- function() {
  tr(
    list(
      "Ignorar o pareamento desperdiça precisão e controle" = paste(
        "aplicar o teste t independente a dados pareados positivamente correlacionados trata a variação entre indivíduos",
        "como ruído amostral, inflando o erro padrão e reduzindo o poder do teste (Agresti e Finlay, seção 7.4,",
        "pp. 196–197). O pareamento existe justamente para que os dois elementos de cada par sejam homogêneos em tudo,",
        "exceto no fator comparado (Morettin e Bussab, seção 13.1, p. 364)."
      ),
      "Ponto exterior marginal vs. diferença comportada" = shiny::tagList(
        "no Exemplo 7.5 de Agresti e Finlay (Figura 7.3 e p. 196), o aluno 28 é ponto exterior (", shiny::em("outlier"), ") tanto sem celular (814 ms) quanto ",
        "com celular (960 ms), mas sua diferença (146 ms) acompanha o restante da amostra; a suposição de normalidade do t ",
        "pareado recai sobre as diferenças Dᵢ, não sobre Xᵢ e Yᵢ separadamente."
      ),
      "Parear sem correlação positiva custa graus de liberdade" = paste(
        "o teste pareado usa n − 1 graus de liberdade em vez de 2n − 2; se os pares forem formados por critérios sem",
        "relação com a resposta (ρ ≈ 0) ou negativamente correlacionados (ρ < 0), o erro padrão não cai — ou até aumenta."
      ),
      "Efeitos de ordem, maturação e seleção da amostra" = paste(
        "em estudos antes-e-depois sem grupo de controle ou sem aleatorizar a ordem das condições (estudo cruzado),",
        "aprendizado, fadiga ou choques temporais confundem D̄: se todos passam à condição tratada no segundo período, o",
        "efeito não se distingue do intercepto de período δ₀ (Wooldridge, seção 13.3, p. 462), e um grupo de controle",
        "resolve isso (seção 13.4, eqs. 13.25–13.26, p. 467). Além disso, amostras de voluntários limitam a generalização",
        "populacional (Agresti e Finlay, seção 7.4, p. 196)."
      )
    ),
    list(
      "Ignoring pairing wastes precision and confounding control" = paste(
        "running an independent-samples t test on positively correlated pairs treats between-subject heterogeneity as",
        "random noise, inflating the standard error and lowering statistical power (Agresti and Finlay, section 7.4,",
        "pp. 196–197). Pairing exists precisely so that both members of a pair are alike in every respect except the",
        "factor being compared (Morettin and Bussab, section 13.1, p. 364)."
      ),
      "Marginal outlier vs. well-behaved difference" = paste(
        "in Agresti and Finlay's Example 7.5 (Figure 7.3 and p. 196), student 28 is an outlier both without (814 ms) and",
        "with a cell phone (960 ms), yet their difference (146 ms) fits the rest of the sample; the normality assumption",
        "of paired t applies to Dᵢ, not to Xᵢ and Yᵢ separately."
      ),
      "Pairing without positive correlation costs degrees of freedom" = paste(
        "paired t uses n − 1 degrees of freedom instead of 2n − 2; if blocks are formed on variables unrelated to the",
        "outcome (ρ ≈ 0) or negatively correlated (ρ < 0), the standard error fails to shrink — or even grows."
      ),
      "Order effects, maturation and volunteer samples" = paste(
        "in before-and-after studies lacking a control group or randomized condition order (cross-over design), practice,",
        "fatigue or time shocks confound D̄: if every unit switches to the treated condition in the second period, the",
        "effect cannot be separated from the period intercept δ₀ (Wooldridge, section 13.3, p. 462), and a control group",
        "solves this (section 13.4, eqs. 13.25–13.26, p. 467). Moreover, volunteer samples restrict external",
        "generalization (Agresti and Finlay, section 7.4, p. 196)."
      )
    )
  )
}

mod_pareadas_ui <- function(id) {
  ns <- shiny::NS(id)
  pr_lista <- presets_pareadas()
  escolhas_pr <- stats::setNames(names(pr_lista), purrr::map_chr(pr_lista, "rotulo"))

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 340,
      shiny::selectInput(ns("preset_par"), tr("Exemplo ou cenário", "Example or scenario"), choices = escolhas_pr, selected = "af_7_5"),
      shiny::uiOutput(ns("nota_preset_par")),
      shiny::radioButtons(
        ns("fonte_par"),
        tr("Origem dos pares", "Pair source"),
        choices = stats::setNames(
          c("celular", "sim"),
          c(
            tr("Dados reais: celular na direção (Ex. 7.5)", "Real data: cell phone driving (Ex. 7.5)"),
            tr("Pares simulados", "Simulated pairs")
          )
        ),
        selected = "celular"
      ),
      shiny::radioButtons(
        ns("visao_par"),
        tr("Gráfico exibido", "Displayed chart"),
        choices = stats::setNames(
          c("pares", "diferencas"),
          c(
            tr("Pares ligados (Yᵢ → Xᵢ)", "Connected pairs (Yᵢ → Xᵢ)"),
            tr("Diferenças Dᵢ = Xᵢ − Yᵢ", "Differences Dᵢ = Xᵢ − Yᵢ")
          )
        ),
        selected = "pares"
      ),
      shiny::radioButtons(
        ns("alt_par"),
        tr("Alternativa H₁ (para μ_D)", "Alternative H₁ (for μ_D)"),
        choices = stats::setNames(
          c("bilateral", "maior", "menor"),
          c(tr("≠ 0", "≠ 0"), tr("> 0", "> 0"), tr("< 0", "< 0"))
        ),
        selected = "bilateral",
        inline = TRUE
      ),
      shiny::conditionalPanel(
        condition = "input.fonte_par == 'sim'",
        ns = ns,
        shiny::sliderInput(ns("diff_par"), tr("Diferença média δ = μ₁ − μ₂", "Mean difference δ = μ₁ − μ₂"), min = -4, max = 6, value = 2.5, step = 0.5),
        shiny::sliderInput(ns("corr_par"), tr("Correlação entre pares ρ", "Within-pair correlation ρ"), min = -0.40, max = 0.95, value = 0.80, step = 0.05),
        bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::numericInput(ns("sd_par"), tr("DP marginal σ", "Marginal SD σ"), value = 6, min = 0.5, max = 50, step = 0.5),
          shiny::numericInput(ns("n_par"), tr("Pares n", "Pairs n"), value = 25, min = 5, max = 80, step = 1)
        ),
        shiny::checkboxInput(ns("outlier_comum"), tr("Incluir unidade com efeito fixo extremo (aᵢ)", "Include unit with extreme fixed effect (aᵢ)"), value = FALSE),
        shiny::actionButton(ns("sortear"), tr("Sortear novos pares", "Draw new pairs"), class = "btn-sm btn-primary mb-2")
      ),
      shiny::sliderInput(ns("alpha_par"), tr("Nível de significância α", "Significance level α"), min = 0.01, max = 0.10, value = 0.05, step = 0.01)
    ),
    bslib::layout_columns(
      fill = FALSE,
      bslib::value_box(
        title = tr("Média das diferenças D̄", "Mean difference D̄"),
        value = shiny::textOutput(ns("vb_dbar")),
        shiny::textOutput(ns("vb_dbar_sub")),
        theme = "primary"
      ),
      bslib::value_box(
        title = tr("Erro padrão: pareado vs. independente", "Standard error: paired vs. independent"),
        value = shiny::textOutput(ns("vb_ep_par")),
        shiny::textOutput(ns("vb_ep_par_sub")),
        theme = "info"
      ),
      bslib::value_box(
        title = shiny::textOutput(ns("vb_tpar_titulo")),
        value = shiny::textOutput(ns("vb_tpar_val")),
        shiny::textOutput(ns("vb_tpar_sub")),
        theme = NULL
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(shiny::textOutput(ns("titulo_graf_par"))),
        bslib::card_body(shiny::plotOutput(ns("grafico_par"), height = "370px"))
      ),
      bslib::card(
        bslib::card_header(tr("Ganho de precisão ao parear vs. ignorar pareamento", "Precision gain from pairing vs. ignoring pairing")),
        bslib::card_body(
          shiny::uiOutput(ns("tabela_par")),
          shiny::hr(),
          shiny::uiOutput(ns("leitura_par"))
        )
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(texto_pareadas())
      ),
      cartao_cuidados(tr("Cuidados", "Watch out"), cuidados_pareadas())
    )
  )
}

mod_pareadas_server <- function(id, modo = shiny::reactive("light")) {
  shiny::moduleServer(id, function(input, output, session) {
    aplicar_preset_par <- function(chave) {
      pr_all <- presets_pareadas()
      if (identical(chave, "livre") || is.null(pr_all[[chave]])) return(invisible(NULL))
      pr <- pr_all[[chave]]
      shiny::updateRadioButtons(session, "fonte_par", selected = pr$fonte)
      shiny::updateRadioButtons(session, "alt_par", selected = pr$alt)
      shiny::updateSliderInput(session, "alpha_par", value = pr$alpha)
      shiny::updateSliderInput(session, "diff_par", value = pr$diff_par)
      shiny::updateSliderInput(session, "corr_par", value = pr$corr_par)
      shiny::updateNumericInput(session, "sd_par", value = pr$sd_par)
      shiny::updateNumericInput(session, "n_par", value = pr$n_par)
      shiny::updateCheckboxInput(session, "outlier_comum", value = pr$outlier_comum)
    }

    shiny::observeEvent(input$preset_par, ignoreInit = TRUE, {
      shiny::req(input$preset_par)
      aplicar_preset_par(input$preset_par)
    })

    shiny::observeEvent(input$restaurar_preset_par, {
      shiny::req(input$preset_par)
      aplicar_preset_par(input$preset_par)
    })

    preset_par_intacto <- function(pr) {
      base_ok <- identical(input$fonte_par, pr$fonte) &&
        identical(input$alt_par, pr$alt) &&
        isTRUE(abs(input$alpha_par - pr$alpha) < 1e-6)
      if (!base_ok) return(FALSE)
      if (identical(pr$fonte, "celular")) return(TRUE)
      isTRUE(abs(input$diff_par - pr$diff_par) < 1e-6) &&
        isTRUE(abs(input$corr_par - pr$corr_par) < 1e-6) &&
        isTRUE(abs(input$sd_par - pr$sd_par) < 1e-6) &&
        isTRUE(input$n_par == pr$n_par) &&
        identical(isTRUE(input$outlier_comum), isTRUE(pr$outlier_comum))
    }

    output$nota_preset_par <- shiny::renderUI({
      shiny::req(input$preset_par)
      if (identical(input$preset_par, "livre")) return(NULL)
      pr <- presets_pareadas()[[input$preset_par]]
      if (is.null(pr)) return(NULL)
      if (!preset_par_intacto(pr)) {
        return(shiny::p(
          class = "small text-muted mb-2",
          tr("Parâmetros alterados em relação ao exemplo. ", "Parameters changed from the example. "),
          shiny::actionLink(session$ns("restaurar_preset_par"), tr("Restaurar exemplo", "Restore example"))
        ))
      }
      shiny::p(class = "small text-muted mb-2", pr$nota)
    })

    base_par <- shiny::reactive({
      input$sortear
      gerar_base_pareada(n_max = 80L)
    })

    res <- shiny::reactive({
      shiny::req(input$fonte_par, input$alt_par, is.finite(input$alpha_par))

      if (identical(input$fonte_par, "celular")) {
        cel <- dados_celular_af()
        return(calcular_pareado(cel$com_celular, cel$sem_celular, alt = input$alt_par, alpha = input$alpha_par))
      }

      shiny::validate(
        shiny::need(
          !is.null(input$sd_par) && is.finite(input$sd_par) && input$sd_par > 0,
          tr("Informe um desvio padrão σ maior que zero.", "Enter a standard deviation σ greater than zero.")
        ),
        shiny::need(
          !is.null(input$n_par) && is.finite(input$n_par) && input$n_par >= 5 && input$n_par <= 80,
          tr("Informe um número de pares n entre 5 e 80.", "Enter a number of pairs n between 5 and 80.")
        ),
        shiny::need(
          !is.null(input$diff_par) && is.finite(input$diff_par) && !is.null(input$corr_par) && is.finite(input$corr_par),
          tr("Informe valores numéricos para δ e ρ.", "Enter numeric values for δ and ρ.")
        )
      )
      pares <- construir_pares_sim(
        base_par(), n = input$n_par, diff_mu = input$diff_par,
        corr_pares = input$corr_par, sd_par = input$sd_par, outlier_comum = isTRUE(input$outlier_comum)
      )
      calcular_pareado(pares$x, pares$y, alt = input$alt_par, alpha = input$alpha_par)
    })

    output$vb_dbar <- shiny::renderText(fmt_sinal(res()$m_d, 2))

    output$vb_dbar_sub <- shiny::renderText({
      r <- res()
      sprintf(tr("S_D = %s | r amostral = %s (n = %d)", "S_D = %s | sample r = %s (n = %d)"), fmt_num(r$sd_d, 2), fmt_num(r$r_cor, 2), r$n)
    })

    output$vb_ep_par <- shiny::renderText({
      r <- res()
      sprintf("%s vs. %s", fmt_num(r$ep_par, 2), fmt_num(r$ep_ind, 2))
    })

    output$vb_ep_par_sub <- shiny::renderText({
      r <- res()
      if (r$reducao_ep >= 0) {
        sprintf(tr("Redução de %s no erro padrão", "%s reduction in standard error"), fmt_pct(r$reducao_ep, 1))
      } else {
        sprintf(tr("Aumento de %s no ep (r < 0)", "%s increase in se (r < 0)"), fmt_pct(abs(r$reducao_ep), 1))
      }
    })

    output$vb_tpar_titulo <- shiny::renderText({
      r <- res()
      sprintf(tr("t pareado (gl = %d, α = %s)", "Paired t (df = %d, α = %s)"), r$gl_par, fmt_pct(r$alpha, 0))
    })

    output$vb_tpar_val <- shiny::renderText({
      r <- res()
      sprintf("t = %s (%s)", fmt_num(r$t_par_stat, 2), fmt_rot_p(r$p_par, 4))
    })

    output$vb_tpar_sub <- shiny::renderText({
      r <- res()
      sprintf(tr("IC %s: %s", "%s CI: %s"), fmt_pct(1 - r$alpha, 0), fmt_ic(r$ic_par[1], r$ic_par[2], 2))
    })

    output$titulo_graf_par <- shiny::renderText({
      if (identical(input$visao_par, "diferencas")) {
        tr("Distribuição das diferenças Dᵢ = Xᵢ − Yᵢ, valor nulo e IC", "Distribution of differences Dᵢ = Xᵢ − Yᵢ, null value and CI")
      } else {
        tr("Mesmas unidades medidas nas duas condições (Yᵢ → Xᵢ)", "Same units measured under both conditions (Yᵢ → Xᵢ)")
      }
    })

    output$grafico_par <- shiny::renderPlot({
      r <- res()
      pal <- paleta_modo(modo())

      if (identical(input$visao_par, "diferencas")) {
        df_d <- data.frame(d = r$d)
        bins_uso <- min(18L, max(8L, round(sqrt(r$n) * 2.5)))

        ggplot2::ggplot(df_d, ggplot2::aes(x = d)) +
          ggplot2::annotate(
            "rect", xmin = r$ic_par[1], xmax = r$ic_par[2], ymin = -Inf, ymax = Inf,
            fill = pal$destaque, alpha = 0.16
          ) +
          ggplot2::geom_histogram(bins = bins_uso, fill = pal$neutro, colour = pal$fundo, alpha = 0.85) +
          ggplot2::geom_vline(xintercept = 0, colour = pal$referencia, linetype = "dashed", linewidth = 0.95) +
          ggplot2::geom_vline(xintercept = r$m_d, colour = pal$destaque, linewidth = 1.1) +
          ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          ggplot2::labs(
            title = sprintf(
              tr("Média das diferenças = %s | IC %s %s", "Mean difference = %s | %s CI %s"),
              fmt_sinal(r$m_d, 2), fmt_pct(1 - r$alpha, 0), fmt_ic(r$ic_par[1], r$ic_par[2], 2)
            ),
            subtitle = sprintf(
              tr("Desvio S_D = %s | ep pareado = %s vs. ep indep. = %s", "SD S_D = %s | paired se = %s vs. indep. se = %s"),
              fmt_num(r$sd_d, 2), fmt_num(r$ep_par, 2), fmt_num(r$ep_ind, 2)
            ),
            x = if (identical(input$fonte_par, "celular")) tr("Diferença Com − Sem celular (ms)", "Difference Cell − No cell (ms)") else expression(D[i] == X[i] - Y[i]),
            y = tr("Contagem de pares", "Pair count"),
            caption = com_cores(
              tr("Linha e faixa {destaque_f}: média e IC | Tracejado {referencia}: H0 (zero)", "{Destaque} line and band: mean and CI | {Referencia} dashed: H0 (zero)"),
              modo()
            )
          ) +
          tema_grafico(modo())
      } else {
        rot_etapas <- if (identical(input$fonte_par, "celular")) {
          c(tr("Sem celular (Y)", "No cell phone (Y)"), tr("Com celular (X)", "Cell phone (X)"))
        } else {
          c(tr("Condição base (Y)", "Baseline (Y)"), tr("Tratamento / Pós (X)", "Treatment / Post (X)"))
        }
        df_seg <- data.frame(id = seq_len(r$n), y_antes = r$y, y_depois = r$x)
        df_pts <- data.frame(
          etapa = factor(c(rep(rot_etapas[1], r$n), rep(rot_etapas[2], r$n)), levels = rot_etapas),
          pos = c(rep(1, r$n), rep(2, r$n)),
          valor = c(r$y, r$x),
          stringsAsFactors = FALSE
        )

        ggplot2::ggplot() +
          ggplot2::geom_segment(
            data = df_seg,
            ggplot2::aes(x = 1, xend = 2, y = y_antes, yend = y_depois),
            colour = pal$neutro, alpha = 0.65, linewidth = 0.55
          ) +
          ggplot2::geom_point(
            data = df_pts,
            ggplot2::aes(x = pos, y = valor, colour = etapa),
            size = 2.3, alpha = 0.88
          ) +
          ggplot2::annotate(
            "segment", x = 1, xend = 2, y = r$m_y, yend = r$m_x,
            colour = pal$referencia, linewidth = 1.4
          ) +
          ggplot2::annotate(
            "point", x = c(1, 2), y = c(r$m_y, r$m_x),
            shape = 23, size = 3.8, fill = pal$referencia, colour = pal$linha, stroke = 0.9
          ) +
          ggplot2::scale_x_continuous(breaks = c(1, 2), labels = rot_etapas, limits = c(0.68, 2.32)) +
          ggplot2::scale_colour_manual(values = c(pal$apoio, pal$destaque)) +
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          ggplot2::labs(
            title = sprintf(
              tr("Diferença média = %s | r = %s", "Mean difference = %s | r = %s"),
              fmt_sinal(r$m_d, 2), fmt_num(r$r_cor, 2)
            ),
            subtitle = sprintf(
              tr("Médias: %s → %s | ep pareado = %s (indep. = %s)", "Means: %s → %s | paired se = %s (indep. = %s)"),
              fmt_num(r$m_y, 2), fmt_num(r$m_x, 2), fmt_num(r$ep_par, 2), fmt_num(r$ep_ind, 2)
            ),
            x = NULL,
            y = if (identical(input$fonte_par, "celular")) tr("Tempo de reação (ms)", "Reaction time (ms)") else tr("Medida observada", "Observed measurement"),
            caption = com_cores(
              tr("Segmento {referencia}: trajetória das médias | Linhas finas: cada par i", "{Referencia} segment: trajectory of means | Thin lines: each pair i"),
              modo()
            )
          ) +
          tema_grafico(modo())
      }
    }, alt = shiny::reactive({
      r <- res()
      sprintf(
        tr(
          "Comparação de %d pares com diferença média %s, correlação %s, t pareado %s e valor-p %s.",
          "Comparison of %d pairs with mean difference %s, correlation %s, paired t %s and p-value %s."
        ),
        r$n, fmt_sinal(r$m_d, 2), fmt_num(r$r_cor, 2), fmt_num(r$t_par_stat, 2), fmt_valor_p(r$p_par, 4)
      )
    }))

    output$tabela_par <- shiny::renderUI({
      r <- res()
      conf_txt <- fmt_pct(1 - r$alpha, 0)
      df <- data.frame(
        Analise = c(
          tr("t pareado (Dᵢ = Xᵢ − Yᵢ)", "Paired t (Dᵢ = Xᵢ − Yᵢ)"),
          tr("Wilcoxon pareado (postos)", "Paired Wilcoxon (signed ranks)"),
          tr("t de Welch indep. (ignora par)", "Indep. Welch t (ignores pair)")
        ),
        EP = c(fmt_num(r$ep_par, 2), "—", fmt_num(r$ep_ind, 2)),
        Estat = c(fmt_num(r$t_par_stat, 2), sprintf("T⁺ = %s", fmt_num(r$w_stat, 0)), fmt_num(r$t_ind_stat, 2)),
        GL = c(as.character(r$gl_par), "—", fmt_num(r$gl_ind, 1)),
        ValorP = c(fmt_valor_p(r$p_par, 4), fmt_valor_p(r$p_wilcox, 4), fmt_valor_p(r$p_ind, 4)),
        IC = c(
          fmt_ic(r$ic_par[1], r$ic_par[2], 2),
          fmt_ic(r$ic_wilcox[1], r$ic_wilcox[2], 2),
          fmt_ic(r$ic_ind[1], r$ic_ind[2], 2)
        ),
        stringsAsFactors = FALSE
      )
      names(df) <- c(
        tr("Análise", "Analysis"),
        tr("ep", "se"),
        tr("Estatística", "Statistic"),
        tr("gl", "df"),
        tr("Valor-p", "p-value"),
        sprintf(tr("IC %s", "%s CI"), conf_txt)
      )
      tabela_html(df, c("", "num", "num", "num", "num", "num"))
    })

    output$leitura_par <- shiny::renderUI({
      r <- res()
      contraste_dec <- if (r$rejeita_par && !r$rejeita_ind) {
        tr(
          " Repare na divergência: o teste pareado rejeita H₀, ao passo que tratar os mesmos dados como amostras independentes perderia significância.",
          " Notice the divergence: the paired test rejects H₀, whereas treating the exact same numbers as independent samples would miss significance."
        )
      } else {
        ""
      }

      # Com H₁ unilateral, o dual do teste é o limite unilateral; o IC da tabela segue bilateral
      extra_uni <- if (!is.null(r$lim_par)) {
        lim_txt <- if (identical(r$alt, "maior")) {
          sprintf("μ_D ≥ %s", fmt_num(r$lim_par[1], 2))
        } else {
          sprintf("μ_D ≤ %s", fmt_num(r$lim_par[2], 2))
        }
        sprintf(tr(" Limite unilateral %s (dual do t pareado): %s.", " One-sided %s bound (paired t dual): %s."), fmt_pct(1 - r$alpha, 0), lim_txt)
      } else {
        ""
      }

      txt <- sprintf(
        tr(
          "Identidade amostral: S_D² = %s = S_X² (%s) + S_Y² (%s) − 2·r·S_X·S_Y.%s%s",
          "Sample identity: S_D² = %s = S_X² (%s) + S_Y² (%s) − 2·r·S_X·S_Y.%s%s"
        ),
        fmt_num(r$sd_d^2, 1), fmt_num(r$sd_x^2, 1), fmt_num(r$sd_y^2, 1), extra_uni, contraste_dec
      )
      shiny::p(class = "mb-0 small", txt)
    })
  })
}
