# =============================================================================
# Script:  mod_propriedades.R (Aba 1: Propriedades de estimadores pontuais)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-02
#
# Entrada:
#   - População de origem, tamanho amostral n, desvio padrão σ, nº de amostras
#     e botão de novo sorteio
# Saída:
#   - Comparação de eficiência (média vs. mediana) e troca viés-variância na
#     variância amostral (S², σ̂² e divisor n + 1)
# =============================================================================

texto_propriedades <- function() {
  tr(
    shiny::withMathJax(
      shiny::p(
        "Um mesmo parâmetro admite diferentes regras de estimação a partir da amostra, e escolher entre elas exige",
        "avaliar a distribuição amostral de cada regra ao longo de repetições do sorteio. Morettin e Bussab (seções",
        "11.1 e 11.2) e Casella e Berger (Definições 7.1.1, 7.3.1 e 7.3.2) separam o estimador \\(W = h(X_1, \\dots, X_n)\\),",
        "que é variável aleatória, da estimativa realizada numa amostra específica, resumindo o erro quadrático médio",
        "pela decomposição \\(\\text{EQM}_\\theta(W) = E_\\theta[(W - \\theta)^2] = \\text{Var}_\\theta(W) + [\\text{Viés}_\\theta(W)]^2\\)",
        "(Casella e Berger, eq. 7.3.1). Quando \\(\\text{Viés}_\\theta(W) \\to 0\\) e \\(\\text{Var}_\\theta(W) \\to 0\\)",
        "à medida que \\(n \\to \\infty\\), a sequência de estimadores é consistente em probabilidade (Morettin e",
        "Bussab, seção 11.2 e Problema 34; Casella e Berger, Definição 10.1.1 e Teorema 10.1.3)."
      ),
      shiny::p(
        "Entre estimadores não viesados do centro populacional \\(\\mu\\), a comparação de EQM se reduz à variância.",
        "Sob população normal, tanto \\(\\bar{X}\\) quanto a mediana amostral são não viesados para \\(\\mu\\), mas",
        "\\(\\bar{X}\\) atinge o limite inferior de Cramér-Rao \\(\\sigma^2/n\\) (Casella e Berger, Teorema 7.3.9 e",
        "Exemplo 7.3.3), ao passo que a mediana tem variância assintótica \\((\\pi/2)\\sigma^2/n \\approx 1{,}571\\,\\sigma^2/n\\)",
        "e erro padrão cerca de 25% maior, \\(1{,}253\\,\\sigma/\\sqrt{n}\\) (Morettin e Bussab, Exemplo 11.7; Agresti",
        "e Finlay, seções 5.1 e 5.5). De forma mais específica, a eficiência relativa assintótica (ARE, Casella e",
        "Berger, Definição 10.1.16 e Exemplos 10.2.3–10.2.4) da mediana frente a \\(\\bar{X}\\) vale \\(2/\\pi \\approx 0{,}64\\)",
        "na normal, mas salta para \\(2{,}00\\) na dupla exponencial (Laplace), dado que caudas mais pesadas inflam",
        "a variância da média. Já numa população assimétrica à direita, Agresti e Finlay (seção 5.1, Figura 5.1)",
        "lembram que a mediana amostral converge para a mediana populacional, tornando-se viesada se usada como",
        "estimador de \\(\\mu\\)."
      ),
      shiny::p(
        "E na estimação de \\(\\sigma^2\\), exigir viés zero garante o menor EQM? Casella e Berger (Exemplos 7.3.4 e",
        "7.3.26) mostram que não: sob normalidade, \\(S^2\\) (divisor \\(n - 1\\)) é não viesado com",
        "\\(\\text{EQM}(S^2) = 2\\sigma^4/(n - 1)\\), enquanto o estimador de máxima verossimilhança \\(\\hat{\\sigma}^2\\)",
        "(divisor \\(n\\)) introduz viés negativo \\(-\\sigma^2/n\\), mas reduz a variância o bastante para alcançar",
        "\\(\\text{EQM}(\\hat{\\sigma}^2) = [(2n - 1)/n^2]\\sigma^4 < \\text{EQM}(S^2)\\). Na família \\(bS^2\\), a",
        "escolha que minimiza a perda quadrática chega a usar o divisor \\(n + 1\\) (\\(b = (n - 1)/(n + 1)\\),",
        "\\(\\text{EQM} = 2\\sigma^4/(n + 1)\\)), embora sob a perda assimétrica de Stein o ótimo volte a ser",
        "\\(S^2\\) (Casella e Berger, Exemplo 7.3.27)."
      ),
      shiny::p(
        class = "mb-0",
        shiny::strong("Experimente:"),
        " comece na população normal com \\(n = 80\\) e confira a razão \\(\\text{Var}(\\bar{X})/\\text{Var}(\\text{mediana})\\)",
        "perto de \\(0{,}65\\); com \\(n = 10\\) ela sobe para cerca de \\(0{,}72\\), porque \\(2/\\pi\\) é um limite",
        "assintótico. Veja também a queda de EQM de \\(S^2\\) para \\(\\hat{\\sigma}^2\\) e para o divisor \\(n + 1\\).",
        "Em seguida, troque para a dupla exponencial (Laplace): ambas seguem centradas em \\(\\mu = 50\\), mas a curva",
        "da mediana fica mais estreita que a de \\(\\bar{X}\\) (razão perto de \\(1{,}5\\) com \\(n = 20\\), ainda abaixo",
        "do limite \\(2\\)). Por fim, mude para a exponencial deslocada e veja a mediana estacionar abaixo da linha",
        "tracejada de \\(\\mu = 50\\)."
      )
    ),
    shiny::withMathJax(
      shiny::p(
        "A single parameter admits several estimation rules from the sample, and choosing among them requires",
        "evaluating each rule's sampling distribution across repeated draws. Morettin and Bussab (sections 11.1 and",
        "11.2) and Casella and Berger (Definitions 7.1.1, 7.3.1 and 7.3.2) separate the estimator \\(W = h(X_1, \\dots, X_n)\\),",
        "which is a random variable, from the estimate realized in one sample, decomposing mean squared error as",
        "\\(\\text{MSE}_\\theta(W) = E_\\theta[(W - \\theta)^2] = \\text{Var}_\\theta(W) + [\\text{Bias}_\\theta(W)]^2\\)",
        "(Casella and Berger, eq. 7.3.1). Whenever \\(\\text{Bias}_\\theta(W) \\to 0\\) and \\(\\text{Var}_\\theta(W) \\to 0\\)",
        "as \\(n \\to \\infty\\), the sequence of estimators is consistent in probability (Morettin and Bussab,",
        "section 11.2 and Problem 34; Casella and Berger, Definition 10.1.1 and Theorem 10.1.3)."
      ),
      shiny::p(
        "Among unbiased estimators of the population mean \\(\\mu\\), comparing MSE reduces to comparing variances.",
        "Under a normal population, both \\(\\bar{X}\\) and the sample median are unbiased for \\(\\mu\\), yet",
        "\\(\\bar{X}\\) attains the Cramér-Rao lower bound \\(\\sigma^2/n\\) (Casella and Berger, Theorem 7.3.9 and",
        "Example 7.3.3), whereas the median has asymptotic variance \\((\\pi/2)\\sigma^2/n \\approx 1.571\\,\\sigma^2/n\\)",
        "and a standard error roughly 25% larger, \\(1.253\\,\\sigma/\\sqrt{n}\\) (Morettin and Bussab, Example 11.7;",
        "Agresti and Finlay, sections 5.1 and 5.5). More specifically, the asymptotic relative efficiency (ARE, Casella",
        "and Berger, Definition 10.1.16 and Examples 10.2.3–10.2.4) of the median relative to \\(\\bar{X}\\) equals",
        "\\(2/\\pi \\approx 0.64\\) under the normal, but jumps to \\(2.00\\) under the double exponential (Laplace),",
        "since heavier tails inflate the variance of the mean. Under a right-skewed population, on the other hand,",
        "Agresti and Finlay (section 5.1, Figure 5.1) point out that the sample median targets the population median,",
        "becoming downward biased if treated as an estimator of \\(\\mu\\)."
      ),
      shiny::p(
        "When estimating \\(\\sigma^2\\), does requiring zero bias guarantee the smallest MSE? Casella and Berger",
        "(Examples 7.3.4 and 7.3.26) show that it does not: under normality, \\(S^2\\) (divisor \\(n - 1\\)) is unbiased",
        "with \\(\\text{MSE}(S^2) = 2\\sigma^4/(n - 1)\\), whereas the maximum likelihood estimator \\(\\hat{\\sigma}^2\\)",
        "(divisor \\(n\\)) introduces negative bias \\(-\\sigma^2/n\\) yet cuts variance enough to achieve",
        "\\(\\text{MSE}(\\hat{\\sigma}^2) = [(2n - 1)/n^2]\\sigma^4 < \\text{MSE}(S^2)\\). Within the class \\(bS^2\\),",
        "squared-error loss is minimized at divisor \\(n + 1\\) (\\(b = (n - 1)/(n + 1)\\), \\(\\text{MSE} = 2\\sigma^4/(n + 1)\\)),",
        "although under Stein's asymmetric scale loss the optimal choice returns to \\(S^2\\) (Casella and Berger,",
        "Example 7.3.27)."
      ),
      shiny::p(
        class = "mb-0",
        shiny::strong("Try it:"),
        " start with the normal population at \\(n = 80\\) and check that \\(\\text{Var}(\\bar{X})/\\text{Var}(\\text{median})\\)",
        "sits near \\(0.65\\); at \\(n = 10\\) it rises to about \\(0.72\\), because \\(2/\\pi\\) is an asymptotic limit.",
        "Also note how MSE drops from \\(S^2\\) to \\(\\hat{\\sigma}^2\\) and to divisor \\(n + 1\\). Next, switch to the",
        "double exponential (Laplace): both curves remain centered at \\(\\mu = 50\\), but the median becomes narrower",
        "than \\(\\bar{X}\\) (ratio near \\(1.5\\) at \\(n = 20\\), still below the limit of \\(2\\)). Finally, switch to",
        "the shifted exponential and watch the median settle below the dashed line at \\(\\mu = 50\\)."
      )
    )
  )
}

cuidados_propriedades <- function() {
  tr(
    list(
      "Cramér-Rao e UMVUE de σ²" = paste(
        "na normal com μ desconhecido, o limite de Cramér-Rao para σ² é 2σ⁴/n, que nenhum estimador não viesado",
        "atinge; ainda assim, S² tem variância 2σ⁴/(n − 1) e é o único UMVUE por suficiência e completude",
        "(Casella e Berger, Exemplos 7.3.14 e 7.3.16 e Teoremas 7.3.23 e 7.5.1)."
      ),
      "Suporte dependente do parâmetro" = paste(
        "a desigualdade de Cramér-Rao supõe que o suporte da densidade não dependa de θ; em U(0, θ),",
        "[(n + 1)/n] max(Xᵢ) é não viesado com variância θ²/[n(n + 2)], menor que θ²/n (Casella e Berger, Exemplo 7.3.13)."
      ),
      "EQM em parâmetros de escala" = paste(
        "como σ² > 0 tem fronteira inferior em zero, a perda quadrática penaliza menos a subestimação que a",
        "superestimação, favorecendo divisores maiores (n ou n + 1); sob a perda de Stein, S² é ótimo (Casella e Berger, seção 7.3.1 e Exemplo 7.3.27)."
      ),
      "Notação entre livros" = paste(
        "Morettin e Bussab usam var(X) com divisor n na descritiva (seção 3.2, eq. 3.7) e, na inferência, distinguem",
        "σ̂² (divisor n, eq. 11.6) de S² (divisor n − 1, eq. 11.9, p. 300); Agresti e Finlay (seções 3.2 e 5.1) usam divisor n − 1 já na descritiva e escrevem ȳ e s²."
      )
    ),
    list(
      "Cramér-Rao bound and UMVUE for σ²" = paste(
        "for a normal with unknown μ, the Cramér-Rao bound for σ² is 2σ⁴/n, which no unbiased estimator attains;",
        "even so, S² has variance 2σ⁴/(n − 1) and is the unique UMVUE by completeness (Casella and Berger,",
        "Examples 7.3.14 and 7.3.16 and Theorems 7.3.23 and 7.5.1)."
      ),
      "Parameter-dependent support" = paste(
        "the Cramér-Rao inequality requires the support not to depend on θ; in U(0, θ), [(n + 1)/n] max(Xᵢ) is",
        "unbiased with variance θ²/[n(n + 2)], strictly below θ²/n (Casella and Berger, Example 7.3.13)."
      ),
      "MSE on scale parameters" = paste(
        "because σ² > 0 is bounded below by zero, squared-error loss penalizes underestimation less than",
        "overestimation, favoring larger divisors (n or n + 1); under Stein's loss, S² is optimal (Casella and Berger, section 7.3.1 and Example 7.3.27)."
      ),
      "Notation across textbooks" = paste(
        "Morettin and Bussab write var(X) with divisor n in descriptive statistics (section 3.2, eq. 3.7) and, in",
        "inference, distinguish σ̂² (divisor n, eq. 11.6) from S² (divisor n − 1, eq. 11.9, p. 300); Agresti and Finlay (sections 3.2 and 5.1) use divisor n − 1 throughout and write ȳ and s²."
      )
    )
  )
}

mod_propriedades_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 320,
      shiny::radioButtons(
        ns("pop_est"),
        tr("População de origem (μ = 50, DP = σ)", "Parent population (μ = 50, SD = σ)"),
        choices = stats::setNames(
          c("normal", "laplace", "exponencial"),
          tr(
            c(
              "Normal N(50, σ²): X̄ eficiente",
              "Dupla exponencial / Laplace: caudas pesadas",
              "Exponencial deslocada: assimétrica à direita"
            ),
            c(
              "Normal N(50, σ²): X̄ efficient",
              "Double exponential / Laplace: heavy tails",
              "Shifted exponential: right-skewed"
            )
          )
        ),
        selected = "normal"
      ),
      shiny::sliderInput(ns("n_est"), tr("Tamanho da amostra n", "Sample size n"), min = 5, max = 80, value = 20, step = 5),
      shiny::sliderInput(ns("sigma_est"), tr("Desvio padrão populacional σ", "Population standard deviation σ"), min = 1, max = 15, value = 5, step = 1),
      shiny::sliderInput(ns("k_est"), tr("Amostras simuladas", "Simulated samples"), min = 500, max = 2000, value = 1000, step = 500, sep = sep_milhar()),
      shiny::actionButton(ns("sortear"), tr("Sortear novamente", "Draw again"), class = "btn-sm btn-primary mt-1", icon = shiny::icon("dice"))
    ),
    bslib::layout_columns(
      fill = FALSE,
      bslib::value_box(
        title = tr("EP simulado: X̄ vs. mediana", "Simulated SE: X̄ vs. median"),
        value = shiny::textOutput(ns("vb_ep_loc")),
        shiny::textOutput(ns("vb_ep_sub")),
        theme = "primary"
      ),
      bslib::value_box(
        title = tr("Razão Var(X̄) / Var(mediana)", "Ratio Var(X̄) / Var(median)"),
        value = shiny::textOutput(ns("vb_are")),
        shiny::textOutput(ns("vb_are_sub")),
        theme = "info"
      ),
      bslib::value_box(
        title = tr("Razão EQM(σ̂²) / EQM(S²)", "Ratio MSE(σ̂²) / MSE(S²)"),
        value = shiny::textOutput(ns("vb_eqm_var")),
        shiny::textOutput(ns("vb_eqm_sub")),
        theme = NULL
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(6, 6)),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(tr("Distribuição amostral de X̄ e da mediana", "Sampling distribution of X̄ and the median")),
        bslib::card_body(shiny::plotOutput(ns("grafico_est"), height = "360px"))
      ),
      bslib::card(
        bslib::card_header(tr("Viés, variância e EQM = Var + Viés²", "Bias, variance and MSE = Var + Bias²")),
        bslib::card_body(
          shiny::uiOutput(ns("tabela_est")),
          shiny::p(class = "small text-muted mt-2 mb-0", shiny::textOutput(ns("nota_tabela_est")))
        )
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(texto_propriedades())
      ),
      cartao_cuidados(tr("Cuidados", "Watch out"), cuidados_propriedades())
    )
  )
}

mod_propriedades_server <- function(id, modo = shiny::reactive("light")) {
  shiny::moduleServer(id, function(input, output, session) {
    n_deb <- shiny::debounce(shiny::reactive(input$n_est), 250)
    sigma_deb <- shiny::debounce(shiny::reactive(input$sigma_est), 250)
    k_deb <- shiny::debounce(shiny::reactive(input$k_est), 250)

    mat_base <- shiny::reactive({
      input$sortear
      shiny::req(input$pop_est)
      gerar_base_propriedades(input$pop_est, n_max = 80L, k_max = 2000L)
    })

    sim <- shiny::reactive({
      shiny::req(is.finite(n_deb()), is.finite(sigma_deb()), is.finite(k_deb()), input$pop_est)
      avaliar_propriedades(mat_base(), n = n_deb(), sigma = sigma_deb(), k_rep = k_deb(), pop = input$pop_est)
    })

    output$vb_ep_loc <- shiny::renderText({
      s <- sim()
      sprintf("%s vs. %s", fmt_num(s$res_media["ep"], 3), fmt_num(s$res_mediana["ep"], 3))
    })

    output$vb_ep_sub <- shiny::renderText({
      s <- sim()
      sprintf(tr("EP teórico de X̄: σ/√n = %s", "Theoretical SE of X̄: σ/√n = %s"), fmt_num(s$sigma / sqrt(s$n), 3))
    })

    output$vb_are <- shiny::renderText({
      fmt_num(sim()$razao_var_loc, 3)
    })

    output$vb_are_sub <- shiny::renderText({
      s <- sim()
      if (identical(s$pop, "normal")) {
        tr("ARE na normal (n → ∞): 2/π ≈ 0,637", "ARE under normal (n → ∞): 2/π ≈ 0.637")
      } else if (identical(s$pop, "laplace")) {
        tr("ARE na Laplace (n → ∞): 2,000 (mediana vence)", "ARE under Laplace (n → ∞): 2.000 (median wins)")
      } else {
        sprintf(tr("Mediana populacional = %s (< μ)", "Population median = %s (< μ)"), fmt_num(s$mediana_pop, 2))
      }
    })

    output$vb_eqm_var <- shiny::renderText({
      fmt_pct(sim()$razao_eqm_var, 1)
    })

    output$vb_eqm_sub <- shiny::renderText({
      s <- sim()
      if (identical(s$pop, "normal")) {
        raz_teo <- s$eqm_s2n_teo / s$eqm_s2_teo
        sprintf(tr("Teórico na normal: %s", "Theoretical under normal: %s"), fmt_pct(raz_teo, 1))
      } else {
        sprintf(tr("Viés teórico de σ̂²: −σ²/n = %s", "Theoretical bias of σ̂²: −σ²/n = %s"), fmt_sinal(s$vies_s2n_teo, 2))
      }
    })

    output$grafico_est <- shiny::renderPlot({
      s <- sim()
      p <- paleta_modo(modo())
      # Sem X̄ na legenda: o macron combinante sai deslocado na fonte do ggplot
      rot <- c(tr("Média amostral", "Sample mean"), tr("Mediana amostral", "Sample median"))
      df <- data.frame(
        estimativa = c(s$medias, s$medianas),
        estimador = factor(rep(rot, each = length(s$medias)), levels = rot),
        stringsAsFactors = FALSE
      )

      graf <- ggplot2::ggplot(df, ggplot2::aes(x = estimativa, fill = estimador, colour = estimador)) +
        ggplot2::geom_density(alpha = 0.28, linewidth = 0.95) +
        ggplot2::geom_vline(xintercept = s$mu, colour = p$linha, linetype = "dashed", linewidth = 0.9)

      if (identical(s$pop, "exponencial")) {
        graf <- graf +
          ggplot2::geom_vline(xintercept = s$mediana_pop, colour = p$referencia, linetype = "dotted", linewidth = 0.9)
      }

      cap_txt <- if (identical(s$pop, "exponencial")) {
        sprintf(
          com_cores(
            tr(
              "Tracejada: μ = 50 | Pontilhada {referencia_f}: mediana populacional Md = %s",
              "Dashed: μ = 50 | {Referencia} dotted: population median Md = %s"
            ),
            modo()
          ),
          fmt_num(s$mediana_pop, 2)
        )
      } else {
        tr(
          "Linha tracejada: centro populacional μ = Md = 50",
          "Dashed line: population center μ = Md = 50"
        )
      }

      graf +
        ggplot2::scale_fill_manual(values = c(p$destaque, p$referencia)) +
        ggplot2::scale_colour_manual(values = c(p$destaque, p$referencia)) +
        ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
        ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
        ggplot2::labs(
          title = sprintf(
            tr("Dois estimadores de μ = 50 (n = %d, %s amostras)", "Two estimators of μ = 50 (n = %d, %s samples)"),
            s$n, fmt_num(s$k_rep, 0)
          ),
          subtitle = sprintf("σ = %s | σ² = %s", fmt_num(s$sigma, 0), fmt_num(s$sigma2, 0)),
          x = tr("Estimativa", "Estimate"),
          y = tr("Densidade", "Density"),
          caption = cap_txt,
          fill = NULL, colour = NULL
        ) +
        tema_grafico(modo()) +
        ggplot2::theme(legend.position = "top", legend.justification = "left")
    }, alt = shiny::reactive({
      s <- sim()
      sprintf(
        tr(
          "Curvas de densidade amostral da média X̄ e da mediana em %d amostras de tamanho n = %d da população %s.",
          "Sampling density curves of the sample mean X̄ and median across %d samples of size n = %d from the %s population."
        ),
        s$k_rep, s$n,
        switch(
          s$pop,
          normal = tr("normal", "normal"),
          laplace = tr("dupla exponencial (Laplace)", "double exponential (Laplace)"),
          exponencial = tr("exponencial deslocada", "shifted exponential")
        )
      )
    }))

    output$tabela_est <- shiny::renderUI({
      s <- sim()
      alvo_var <- sprintf("σ² = %s", fmt_num(s$sigma2, 0))
      df <- data.frame(
        Estimador = c(
          "X̄ (μ = 50)",
          tr("Mediana (μ = 50)", "Median (μ = 50)"),
          sprintf("S² [n − 1] (%s)", alvo_var),
          sprintf("σ̂² [n] (%s)", alvo_var),
          sprintf("S̃² [n + 1] (%s)", alvo_var)
        ),
        Vies = c(
          fmt_sinal(s$res_media["vies"], 3),
          fmt_sinal(s$res_mediana["vies"], 3),
          fmt_sinal(s$res_s2_n1["vies"], 2),
          fmt_sinal(s$res_s2_n["vies"], 2),
          fmt_sinal(s$res_s2_ot["vies"], 2)
        ),
        Var = c(
          fmt_num(s$res_media["var"], 3),
          fmt_num(s$res_mediana["var"], 3),
          fmt_num(s$res_s2_n1["var"], 2),
          fmt_num(s$res_s2_n["var"], 2),
          fmt_num(s$res_s2_ot["var"], 2)
        ),
        EQM = c(
          fmt_num(s$res_media["eqm"], 3),
          fmt_num(s$res_mediana["eqm"], 3),
          fmt_num(s$res_s2_n1["eqm"], 2),
          fmt_num(s$res_s2_n["eqm"], 2),
          fmt_num(s$res_s2_ot["eqm"], 2)
        ),
        stringsAsFactors = FALSE
      )
      names(df) <- c(
        tr("Estimador (alvo)", "Estimator (target)"),
        tr("Viés", "Bias"),
        tr("Variância", "Variance"),
        tr("EQM", "MSE")
      )
      tabela_html(df, c("", "num", "num", "num"))
    })

    output$nota_tabela_est <- shiny::renderText({
      s <- sim()
      if (identical(s$pop, "normal")) {
        sprintf(
          tr(
            "Valores teóricos sob normalidade (Exs. 7.3.3, 7.3.4 e 7.3.26): EQM(X̄) = %s, EQM(S²) = %s, EQM(σ̂²) = %s e EQM(S̃²) = %s.",
            "Theoretical values under normality (Exs. 7.3.3, 7.3.4 and 7.3.26): MSE(X̄) = %s, MSE(S²) = %s, MSE(σ̂²) = %s and MSE(S̃²) = %s."
          ),
          fmt_num(s$sigma2 / s$n, 3),
          fmt_num(s$eqm_s2_teo, 2),
          fmt_num(s$eqm_s2n_teo, 2),
          fmt_num(s$eqm_s2ot_teo, 2)
        )
      } else {
        sprintf(
          tr(
            "Qualquer população com variância finita mantém E(X̄) = μ, Var(X̄) = σ²/n = %s e E(S²) = σ² (Casella e Berger, Teo. 5.2.6).",
            "Any population with finite variance preserves E(X̄) = μ, Var(X̄) = σ²/n = %s and E(S²) = σ² (Casella and Berger, Thm. 5.2.6)."
          ),
          fmt_num(s$sigma2 / s$n, 3)
        )
      }
    })
  })
}
