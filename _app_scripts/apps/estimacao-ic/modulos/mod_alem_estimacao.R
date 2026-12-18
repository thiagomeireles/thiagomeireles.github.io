# =============================================================================
# Script:  mod_alem_estimacao.R (Para ir além: MLE e inferência Beta-Binomial)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-02
#
# Entrada:
#   - Cenário dos livros ou valores livres de (n, y), hiperparâmetros Beta(α₀, β₀)
#     e nível γ
# Saída:
#   - Curvas de priori, verossimilhança reescalada e posteriori Beta, estimativas
#     pontuais sob diferentes perdas e comparação entre IC frequentista e
#     conjuntos credíveis (central vs. HPD)
# =============================================================================

texto_alem_estimacao <- function() {
  tr(
    shiny::withMathJax(
      shiny::p(
        "A inferência frequentista e a bayesiana partem da mesma função de verossimilhança, mas diferem na forma de",
        "expressar a incerteza sobre o parâmetro desconhecido: a frequentista recorre à distribuição amostral do",
        "estimador, e a bayesiana a uma distribuição a priori atualizada pelos dados (Morettin e Bussab, seções 11.5",
        "e 11.8, p. 318, lembram que em ambas o parâmetro é fixo; Casella e Berger, seções 7.2.2,",
        "7.2.3 e 9.2.4). Em \\(n\\) ensaios de Bernoulli com \\(y\\) sucessos, o estimador de máxima verossimilhança",
        "(MLE) maximiza \\(L(p \\mid y) \\propto p^y(1 - p)^{n-y}\\) em \\(\\hat{p} = y/n\\) sobre \\([0, 1]\\)",
        "(Casella e Berger, Definição 7.2.4 e Exemplo 7.2.7), gozando de invariância funcional \\(\\widehat{\\tau(p)} = \\tau(\\hat{p})\\)",
        "(Teorema 7.2.10), consistência e eficiência assintótica sob condições de regularidade (Teoremas 10.1.6 e",
        "10.1.12; Agresti e Finlay, seção 5.1, p. 109)."
      ),
      shiny::p(
        "Na formulação bayesiana conjugada (Casella e Berger, Exemplo 7.2.14 e Definição 7.2.15; Gelman et al.,",
        "seções 2.1–2.4, eqs. 2.1–2.3), atribuir a priori \\(p \\sim \\text{Beta}(\\alpha_0, \\beta_0)\\) — interpretável",
        "como \\(\\alpha_0 - 1\\) sucessos e \\(\\beta_0 - 1\\) fracassos prévios — conduz à posteriori fechada",
        "\\(p \\mid y \\sim \\text{Beta}(\\alpha_0 + y,\\,\\beta_0 + n - y)\\). Sob perda quadrática, a regra de Bayes",
        "é a média a posteriori \\(E(p \\mid y) = (\\alpha_0 + y)/(\\alpha_0 + \\beta_0 + n)\\), média ponderada entre",
        "a média a priori \\(\\alpha_0/(\\alpha_0 + \\beta_0)\\) e \\(y/n\\) com peso amostral",
        "\\(w = n/(\\alpha_0 + \\beta_0 + n)\\); sob perda absoluta, a regra ótima passa a ser a mediana a posteriori",
        "(Casella e Berger, Exemplos 7.3.28 e 7.3.30, Tabela 7.3.1). Sob a priori uniforme \\(\\text{Beta}(1, 1)\\)",
        "de Bayes (1763) e Laplace, a moda a posteriori coincide com \\(y/n\\) e a média reproduz a lei de sucessão",
        "de Laplace \\((y + 1)/(n + 2)\\) (Gelman et al., seções 2.1 e 2.3, eq. 2.6)."
      ),
      shiny::p(
        "Nos conjuntos intervalares, a mudança é conceitual: um conjunto de credibilidade \\(A\\) satisfaz",
        "\\(P(p \\in A \\mid y) = \\int_A \\pi(p \\mid y)\\,dp = \\gamma\\) condicionalmente aos dados observados",
        "(Casella e Berger, eq. 9.2.18). Gelman et al. (seção 2.3, pp. 33–34) usam como padrão o intervalo central",
        "de quantis \\([(1-\\gamma)/2,\\,(1+\\gamma)/2]\\), invariante por transformações monótonas como o ",
        shiny::em("logit"), ", ao passo que o Corolário 9.3.10 de Casella e Berger mostra que a região de maior",
        "densidade a posteriori (HPD, \\(\\{p : \\pi(p \\mid y) \\ge k\\}\\)) tem o menor comprimento quando a",
        "posteriori é unimodal. À medida que \\(n\\) cresce, a verossimilhança domina qualquer priori própria, como",
        "ilustram os 980 nascimentos com ", shiny::em("placenta previa"), " na Tabela 2.1 de Gelman et al. (seção 2.4, pp. 37–38)."
      ),
      shiny::p(
        class = "mb-0",
        shiny::strong("Experimente:"),
        " selecione o cenário \"Casella & Berger Tabela 7.3.1 (\\(y = 0\\) em \\(n = 10\\))\" para ver o HPD encostar",
        "em zero \\([0{,}000;\\,0{,}238]\\) enquanto a média e a mediana a posteriori evitam o colapso em zero da",
        "MLE. Depois compare os dois cenários de ", shiny::em("placenta previa"), " (\\(n = 980, y = 437\\)): mesmo",
        "uma priori informativa equivalente a 198 nascimentos centrada em \\(0{,}485\\) quase não desloca a posteriori."
      )
    ),
    shiny::withMathJax(
      shiny::p(
        "Frequentist and Bayesian inference start from the same likelihood function but differ in how they express",
        "uncertainty about the unknown parameter: frequentists use the estimator's sampling distribution, Bayesians",
        "a prior distribution updated by the data (Morettin and Bussab, sections 11.5 and 11.8, p. 318, stress that",
        "the parameter is fixed in both; Casella and Berger, sections 7.2.2, 7.2.3",
        "and 9.2.4). Across \\(n\\) Bernoulli trials with \\(y\\) successes, the maximum likelihood estimator (MLE)",
        "maximizes \\(L(p \\mid y) \\propto p^y(1 - p)^{n-y}\\) at \\(\\hat{p} = y/n\\) over \\([0, 1]\\) (Casella",
        "and Berger, Definition 7.2.4 and Example 7.2.7), enjoying functional invariance \\(\\widehat{\\tau(p)} = \\tau(\\hat{p})\\)",
        "(Theorem 7.2.10), consistency and asymptotic efficiency under regularity conditions (Theorems 10.1.6 and",
        "10.1.12; Agresti and Finlay, section 5.1, p. 109)."
      ),
      shiny::p(
        "In the conjugate Bayesian formulation (Casella and Berger, Example 7.2.14 and Definition 7.2.15; Gelman",
        "et al., sections 2.1–2.4, eqs. 2.1–2.3), placing a \\(p \\sim \\text{Beta}(\\alpha_0, \\beta_0)\\) prior —",
        "interpretable as \\(\\alpha_0 - 1\\) prior successes and \\(\\beta_0 - 1\\) prior failures — yields the",
        "closed-form posterior \\(p \\mid y \\sim \\text{Beta}(\\alpha_0 + y,\\,\\beta_0 + n - y)\\). Under",
        "squared-error loss, the Bayes rule is the posterior mean",
        "\\(E(p \\mid y) = (\\alpha_0 + y)/(\\alpha_0 + \\beta_0 + n)\\), a weighted average of the prior mean",
        "\\(\\alpha_0/(\\alpha_0 + \\beta_0)\\) and \\(y/n\\) with data weight \\(w = n/(\\alpha_0 + \\beta_0 + n)\\);",
        "under absolute-error loss, the optimal rule is the posterior median (Casella and Berger, Examples 7.3.28",
        "and 7.3.30, Table 7.3.1). Under the uniform \\(\\text{Beta}(1, 1)\\) prior of Bayes (1763) and Laplace,",
        "the posterior mode matches \\(y/n\\) and the posterior mean gives Laplace's law of succession",
        "\\((y + 1)/(n + 2)\\) (Gelman et al., sections 2.1 and 2.3, eq. 2.6)."
      ),
      shiny::p(
        "For interval estimation, the shift is conceptual: a credible set \\(A\\) satisfies",
        "\\(P(p \\in A \\mid y) = \\int_A \\pi(p \\mid y)\\,dp = \\gamma\\) conditionally on the observed data",
        "(Casella and Berger, eq. 9.2.18). Gelman et al. (section 2.3, pp. 33–34) default to the central quantile",
        "interval \\([(1-\\gamma)/2,\\,(1+\\gamma)/2]\\), which is invariant under monotone transformations such as",
        "the logit, whereas Casella and Berger's Corollary 9.3.10 shows that the highest posterior density region",
        "(HPD, \\(\\{p : \\pi(p \\mid y) \\ge k\\}\\)) achieves the shortest length whenever the posterior is",
        "unimodal. As \\(n\\) grows, the likelihood overwhelms any proper prior, as illustrated by the 980",
        "placenta previa births in Gelman et al.'s Table 2.1 (section 2.4, pp. 37–38)."
      ),
      shiny::p(
        class = "mb-0",
        shiny::strong("Try it:"),
        " pick \"Casella & Berger Table 7.3.1 (\\(y = 0\\) out of \\(n = 10\\))\" to see the HPD rest against zero",
        "\\([0.000,\\,0.238]\\) while the posterior mean and median avoid the MLE's collapse at zero. Then compare",
        "the two placenta previa presets (\\(n = 980, y = 437\\)): even an informative prior worth 198 prior births",
        "centered at \\(0.485\\) barely moves the posterior."
      )
    )
  )
}

cuidados_alem_estimacao <- function() {
  tr(
    list(
      "Credibilidade não garante cobertura frequentista" = paste(
        "um conjunto com 95% de probabilidade a posteriori condicional a y não tem, em geral, 95% de cobertura em",
        "amostras repetidas para todo p fixo, e vice-versa (Casella e Berger, Exemplos 9.2.17 e 9.2.18); além disso,",
        "médias a posteriori nunca são estimadores não viesados no sentido clássico (Miscellanea 7.5.2)."
      ),
      "Prioris impróprias e escala de parametrização" = paste(
        "uma densidade uniforme em p não é uniforme em logit(p): a uniforme no logit equivale à priori imprópria",
        "Beta(0, 0), que gera posteriori imprópria quando y = 0 ou y = n; já a priori de Jeffreys Beta(1/2, 1/2) é",
        "própria e invariante à reparametrização (Gelman et al., seção 2.8, pp. 52–54)."
      ),
      "Uniforme Beta(1, 1) em eventos muito raros" = paste(
        "em prevalências sabidamente muito baixas, Beta(1, 1) equivale a somar 1 sucesso prévio e pode superestimar",
        "a taxa com poucos dados; Gelman et al. (seção 2.9, pp. 55–56) recomendam prioris fracamente informativas calibradas à escala do problema."
      ),
      "Errata na Tabela 7.3.1 de Casella e Berger" = paste(
        "na linha y = 10 com n = 10 e Beta(1, 1), o livro imprime 0,9137 para a perda quadrática, mas a fórmula",
        "(y + 1)/(n + 2) resulta em 11/12 = 0,9167."
      )
    ),
    list(
      "Credibility does not guarantee frequentist coverage" = paste(
        "a set with 95% posterior probability given y does not in general achieve 95% repeated-sampling coverage for",
        "every fixed p, and vice versa (Casella and Berger, Examples 9.2.17 and 9.2.18); moreover, posterior means",
        "are never unbiased estimators in the frequentist sense (Miscellanea 7.5.2)."
      ),
      "Improper priors and parameterization scale" = paste(
        "a uniform density on p is not uniform on logit(p): uniformity on the logit corresponds to the improper",
        "Beta(0, 0) prior, which yields an improper posterior if y = 0 or y = n, whereas Jeffreys' Beta(1/2, 1/2)",
        "prior is proper and reparameterization-invariant (Gelman et al., section 2.8, pp. 52–54)."
      ),
      "Uniform Beta(1, 1) for rare events" = paste(
        "when true prevalence is known to be tiny, Beta(1, 1) adds one full prior success and can badly overestimate",
        "the rate in small samples; Gelman et al. (section 2.9, pp. 55–56) recommend weakly informative priors calibrated to the substantive scale."
      ),
      "Typo in Casella and Berger's Table 7.3.1" = paste(
        "on row y = 10 with n = 10 and Beta(1, 1), the book prints 0.9137 under squared-error loss, whereas",
        "(y + 1)/(n + 2) equals 11/12 = 0.9167."
      )
    )
  )
}

mod_alem_estimacao_ui <- function(id) {
  ns <- shiny::NS(id)
  pr_lista <- presets_mle_bayes()
  escolhas_pr <- stats::setNames(names(pr_lista), purrr::map_chr(pr_lista, "rotulo"))

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 335,
      shiny::selectInput(ns("preset_bayes"), tr("Cenário de partida", "Starting scenario"), choices = escolhas_pr, selected = "padrao"),
      shiny::uiOutput(ns("nota_preset_bayes")),
      bslib::layout_columns(
        col_widths = c(6, 6),
        shiny::numericInput(ns("n_bayes"), tr("Ensaios n", "Trials n"), value = 20, min = 1, max = 5000, step = 1),
        shiny::numericInput(ns("y_bayes"), tr("Sucessos y", "Successes y"), value = 6, min = 0, max = 5000, step = 1)
      ),
      shiny::hr(),
      bslib::layout_columns(
        col_widths = c(6, 6),
        shiny::numericInput(ns("alpha0"), tr("Priori α₀", "Prior α₀"), value = 1, min = 0.1, max = 500, step = 0.5),
        shiny::numericInput(ns("beta0"), tr("Priori β₀", "Prior β₀"), value = 1, min = 0.1, max = 500, step = 0.5)
      ),
      shiny::sliderInput(ns("gama_bayes"), tr("Nível γ (confiança / credibilidade)", "Level γ (confidence / credibility)"), min = 0.80, max = 0.99, value = 0.95, step = 0.01)
    ),
    bslib::layout_columns(
      fill = FALSE,
      bslib::value_box(
        title = tr("MLE y/n vs. média a posteriori", "MLE y/n vs. posterior mean"),
        value = shiny::textOutput(ns("vb_centros")),
        shiny::textOutput(ns("vb_centros_sub")),
        theme = "primary"
      ),
      bslib::value_box(
        title = tr("Peso amostral n / (α₀ + β₀ + n)", "Data weight n / (α₀ + β₀ + n)"),
        value = shiny::textOutput(ns("vb_peso")),
        shiny::textOutput(ns("vb_peso_sub")),
        theme = "info"
      ),
      bslib::value_box(
        title = tr("Posteriori conjugada", "Conjugate posterior"),
        value = shiny::textOutput(ns("vb_post")),
        shiny::textOutput(ns("vb_post_sub")),
        theme = NULL
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(tr("Priori, verossimilhança reescalada e posteriori Beta", "Prior, rescaled likelihood and Beta posterior")),
        bslib::card_body(shiny::plotOutput(ns("grafico_bayes_est"), height = "370px"))
      ),
      bslib::card(
        bslib::card_header(tr("Comparação frequentista vs. bayesiana", "Frequentist vs. Bayesian comparison")),
        bslib::card_body(shiny::uiOutput(ns("tabela_bayes_est")))
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(texto_alem_estimacao())
      ),
      cartao_cuidados(tr("Cuidados", "Watch out"), cuidados_alem_estimacao())
    )
  )
}

mod_alem_estimacao_server <- function(id, modo = shiny::reactive("light")) {
  shiny::moduleServer(id, function(input, output, session) {
    aplicar_preset_bayes <- function(chave) {
      pr_all <- presets_mle_bayes()
      if (identical(chave, "livre") || is.null(pr_all[[chave]])) return(invisible(NULL))
      pr <- pr_all[[chave]]
      shiny::updateNumericInput(session, "n_bayes", value = pr$n)
      shiny::updateNumericInput(session, "y_bayes", value = pr$y)
      shiny::updateNumericInput(session, "alpha0", value = pr$alpha0)
      shiny::updateNumericInput(session, "beta0", value = pr$beta0)
      shiny::updateSliderInput(session, "gama_bayes", value = pr$gama)
    }

    shiny::observeEvent(input$preset_bayes, ignoreInit = TRUE, {
      shiny::req(input$preset_bayes)
      aplicar_preset_bayes(input$preset_bayes)
    })

    shiny::observeEvent(input$restaurar_preset_bayes, {
      shiny::req(input$preset_bayes)
      aplicar_preset_bayes(input$preset_bayes)
    })

    preset_bayes_intacto <- function(pr) {
      isTRUE(input$n_bayes == pr$n) &&
        isTRUE(input$y_bayes == pr$y) &&
        isTRUE(abs(input$alpha0 - pr$alpha0) < 1e-6) &&
        isTRUE(abs(input$beta0 - pr$beta0) < 1e-6) &&
        isTRUE(abs(input$gama_bayes - pr$gama) < 1e-6)
    }

    output$nota_preset_bayes <- shiny::renderUI({
      shiny::req(input$preset_bayes)
      if (identical(input$preset_bayes, "livre")) return(NULL)
      pr <- presets_mle_bayes()[[input$preset_bayes]]
      if (is.null(pr)) return(NULL)
      if (!preset_bayes_intacto(pr)) {
        return(shiny::p(
          class = "small text-muted mb-2",
          tr("Parâmetros alterados em relação ao cenário. ", "Parameters changed from the starting scenario. "),
          shiny::actionLink(session$ns("restaurar_preset_bayes"), tr("Restaurar exemplo", "Restore example"))
        ))
      }
      shiny::p(class = "small text-muted mb-2", pr$nota)
    })

    res <- shiny::reactive({
      shiny::validate(
        shiny::need(
          !is.null(input$n_bayes) && is.finite(input$n_bayes) && input$n_bayes >= 1,
          tr("Informe ensaios observados n ≥ 1.", "Enter observed trials n ≥ 1.")
        ),
        shiny::need(
          !is.null(input$y_bayes) && is.finite(input$y_bayes) && input$y_bayes >= 0 && input$y_bayes <= input$n_bayes,
          tr("Informe sucessos y entre 0 e n.", "Enter successes y between 0 and n.")
        ),
        shiny::need(
          !is.null(input$alpha0) && is.finite(input$alpha0) && input$alpha0 > 0 &&
            !is.null(input$beta0) && is.finite(input$beta0) && input$beta0 > 0,
          tr("Os hiperparâmetros α₀ e β₀ devem ser positivos para uma priori Beta própria.", "Hyperparameters α₀ and β₀ must be positive for a proper Beta prior.")
        )
      )
      shiny::req(is.finite(input$gama_bayes))
      comparar_mle_bayes(input$n_bayes, input$y_bayes, input$alpha0, input$beta0, input$gama_bayes)
    })

    output$vb_centros <- shiny::renderText({
      r <- res()
      sprintf("%s vs. %s", fmt_num(r$mle, 3), fmt_num(r$media_post, 3))
    })

    output$vb_centros_sub <- shiny::renderText({
      r <- res()
      moda_txt <- if (is.finite(r$moda_post)) fmt_num(r$moda_post, 3) else "—"
      sprintf(
        tr("Mediana post.: %s | Moda post.: %s", "Post. median: %s | Post. mode: %s"),
        fmt_num(r$mediana_post, 3), moda_txt
      )
    })

    output$vb_peso <- shiny::renderText(fmt_pct(res()$peso_dados, 1))
    output$vb_peso_sub <- shiny::renderText({
      r <- res()
      sprintf(
        tr("Média a priori α₀/(α₀+β₀) = %s (peso %s)", "Prior mean α₀/(α₀+β₀) = %s (weight %s)"),
        fmt_num(r$media_priori, 3), fmt_pct(1 - r$peso_dados, 1)
      )
    })

    output$vb_post <- shiny::renderText({
      r <- res()
      sprintf(tr("Beta(%s; %s)", "Beta(%s, %s)"), fmt_num(r$a_post, 1), fmt_num(r$b_post, 1))
    })

    output$vb_post_sub <- shiny::renderText({
      sprintf(tr("DP a posteriori: %s", "Posterior SD: %s"), fmt_num(res()$dp_post, 4))
    })

    output$grafico_bayes_est <- shiny::renderPlot({
      r <- res()
      df <- r$df
      pal <- paleta_modo(modo())
      escala_lik <- df$escala_lik[1]

      rot_curvas <- c(
        tr("Priori Beta", "Beta prior"),
        tr("Verossimilhança (reescalada)", "Likelihood (rescaled)"),
        tr("Posteriori Beta", "Beta posterior")
      )

      df_plot <- data.frame(
        p = rep(df$p, 3L),
        curva = factor(rep(rot_curvas, each = nrow(df)), levels = rot_curvas),
        y = c(df$priori, df$lik_norm * escala_lik, df$post),
        stringsAsFactors = FALSE
      )

      # Faixa sombreada da região HPD sob a curva a posteriori
      em_hpd <- df$p >= r$ic_hpd[1] & df$p <= r$ic_hpd[2]
      df_hpd <- data.frame(p = df$p[em_hpd], post = df$post[em_hpd])

      ggplot2::ggplot(df_plot, ggplot2::aes(x = p, y = y, colour = curva, linetype = curva)) +
        ggplot2::geom_ribbon(
          data = df_hpd,
          ggplot2::aes(x = p, ymin = 0, ymax = post),
          inherit.aes = FALSE, fill = pal$destaque, alpha = 0.18
        ) +
        ggplot2::geom_line(linewidth = 1.05) +
        ggplot2::geom_vline(xintercept = r$mle, colour = pal$referencia, linetype = "dotted", linewidth = 0.8) +
        ggplot2::geom_vline(xintercept = r$media_post, colour = pal$destaque, linetype = "dashed", linewidth = 0.8) +
        ggplot2::scale_colour_manual(values = c(pal$apoio, pal$referencia, pal$destaque)) +
        ggplot2::scale_linetype_manual(values = c("dashed", "dotted", "solid")) +
        ggplot2::coord_cartesian(xlim = r$lim_x) +
        ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
        ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
        ggplot2::labs(
          title = sprintf("MLE = %s | E(p | y) = %s", fmt_num(r$mle, 3), fmt_num(r$media_post, 3)),
          subtitle = sprintf(
            tr("Área sombreada: HPD %s = %s | Central = %s", "Shaded area: %s HPD = %s | Central = %s"),
            fmt_pct(r$gama, 0), fmt_ic(r$ic_hpd[1], r$ic_hpd[2], 3), fmt_ic(r$ic_central[1], r$ic_central[2], 3)
          ),
          x = "p",
          y = tr("Densidade", "Density"),
          caption = tr(
            "Verossimilhança reescalada ao pico da posteriori para comparação visual de forma e suporte",
            "Likelihood rescaled to the posterior peak for visual comparison of shape and support"
          ),
          colour = NULL, linetype = NULL
        ) +
        tema_grafico(modo()) +
        ggplot2::theme(legend.position = "top", legend.justification = "left")
    }, alt = shiny::reactive({
      r <- res()
      sprintf(
        tr(
          "Gráfico comparando a priori Beta(%s; %s), a verossimilhança reescalada (MLE = %s) e a posteriori Beta(%s; %s) com região HPD sombreada.",
          "Plot comparing the Beta(%s, %s) prior, rescaled likelihood (MLE = %s) and Beta(%s, %s) posterior with shaded HPD region."
        ),
        fmt_num(r$alpha0, 1), fmt_num(r$beta0, 1), fmt_num(r$mle, 3),
        fmt_num(r$a_post, 1), fmt_num(r$b_post, 1)
      )
    }))

    output$tabela_bayes_est <- shiny::renderUI({
      r <- res()
      rot_int <- sprintf(tr("Intervalo %s", "%s Interval"), fmt_pct(r$gama, 0))
      df <- data.frame(
        Abordagem = c(
          tr("Frequentista: MLE + Wald", "Frequentist: MLE + Wald"),
          tr("Frequentista: MLE + Wilson", "Frequentist: MLE + Wilson"),
          tr("Bayes (perda quadrática + central)", "Bayes (squared loss + central)"),
          tr("Bayes (perda absoluta + HPD)", "Bayes (absolute loss + HPD)")
        ),
        Ponto = c(
          fmt_num(r$mle, 4),
          fmt_num(r$mle, 4),
          fmt_num(r$media_post, 4),
          fmt_num(r$mediana_post, 4)
        ),
        IC = c(
          fmt_ic(r$ic_wald[1], r$ic_wald[2], 3),
          fmt_ic(r$ic_wilson[1], r$ic_wilson[2], 3),
          fmt_ic(r$ic_central[1], r$ic_central[2], 3),
          fmt_ic(r$ic_hpd[1], r$ic_hpd[2], 3)
        ),
        stringsAsFactors = FALSE
      )
      names(df) <- c(tr("Abordagem", "Approach"), tr("Estimativa", "Estimate"), rot_int)
      tabela_html(df, c("", "num", "num"))
    })
  })
}
