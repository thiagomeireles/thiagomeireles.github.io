# =============================================================================
# Script:  mod_inferencia_conjunta.R (Aba 2: Inferência, R² e Teste F conjunto)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-18
#
# Entrada:
#   - _app_scripts/apps/regressao-multipla/modulos/dados.R
# Saída:
#   - UI e server do módulo de inferência (testes t, R² vs R² ajustado, combinações
#     lineares e teste F de restrições de exclusão conjunta)
# =============================================================================

mod_inferencia_conjunta_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 310,
      shiny::sliderInput(
        ns("n"), tr("Tamanho da amostra (n)", "Sample size (n)"),
        min = 30L, max = 300L, value = 80L, step = 10L
      ),
      shiny::sliderInput(
        ns("rho_12"), tr("Correlação entre X₁ e X₂ (ρ₁₂)", "Correlation between X₁ and X₂ (ρ₁₂)"),
        min = 0.0, max = 0.96, value = 0.90, step = 0.02
      ),
      shiny::sliderInput(
        ns("beta1"), tr("β₁ verdadeiro", "True β₁"),
        min = -1.5, max = 2.0, value = 0.8, step = 0.1
      ),
      shiny::sliderInput(
        ns("beta2"), tr("β₂ verdadeiro", "True β₂"),
        min = -1.5, max = 2.0, value = 0.7, step = 0.1
      ),
      shiny::sliderInput(
        ns("beta3"), tr("β₃ verdadeiro (X₃)", "True β₃ (X₃)"),
        min = -1.5, max = 1.5, value = 0.0, step = 0.1
      ),
      shiny::radioButtons(
        ns("tipo_teste"),
        tr("Hipótese nula testada (H₀)", "Null hypothesis tested (H₀)"),
        choices = stats::setNames(
          c("conjunta_12", "conjunta_34", "igualdade_12"),
          c(
            tr("Exclusão conjunta: β₁ = β₂ = 0", "Joint exclusion: β₁ = β₂ = 0"),
            tr("Exclusão de ruído: β₃ = β₄ = 0", "Noise exclusion: β₃ = β₄ = 0"),
            tr("Igualdade linear: β₁ = β₂", "Linear equality: β₁ = β₂")
          )
        ),
        selected = "conjunta_12"
      ),
      shiny::selectInput(
        ns("alpha"), tr("Nível de significância (α)", "Significance level (α)"),
        choices = c("0,01 (1%)" = "0.01", "0,05 (5%)" = "0.05", "0,10 (10%)" = "0.10"),
        selected = "0.05"
      ),
      shiny::actionButton(ns("sortear"), tr("Nova amostra", "New sample"), class = "btn-outline-primary w-100")
    ),
    bslib::layout_columns(
      col_widths = c(3, 3, 3, 3),
      bslib::value_box(
        title = tr("Estatística F (H₀)", "F statistic (H₀)"),
        value = shiny::textOutput(ns("vb_f")),
        theme = "primary"
      ),
      bslib::value_box(
        title = tr("Valor-p do teste F", "F-test p-value"),
        value = shiny::textOutput(ns("vb_p")),
        theme = "info"
      ),
      bslib::value_box(
        title = tr("R² (irrestrito)", "R² (unrestricted)"),
        value = shiny::textOutput(ns("vb_r2")),
        theme = "primary"
      ),
      bslib::value_box(
        title = tr("R² ajustado (irrestrito)", "Adjusted R² (unrestricted)"),
        value = shiny::textOutput(ns("vb_r2_adj")),
        theme = "info"
      )
    ),
    bslib::card(
      bslib::card_header(tr("Distribuição F sob H₀ e comparação entre modelos", "F distribution under H₀ and model comparison")),
      bslib::card_body(shiny::plotOutput(ns("grafico_f"), height = "340px"))
    ),
    bslib::card(
      bslib::card_header(tr("Coeficientes do modelo irrestrito (testes t individuais) e restrição", "Unrestricted model coefficients (individual t tests) and restriction")),
      bslib::card_body(shiny::uiOutput(ns("tabela_inf")))
    ),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(
          shiny::p(tr(
            "Sob as suposições do Modelo Linear Clássico (MLR.1–MLR.6), cada coeficiente individual segue distribuição t com n − k − 1 graus de liberdade, enquanto q restrições lineares conjuntas seguem F(q, n − k − 1) (Wooldridge, cap. 4; Agresti e Finlay, seções 11.4 e 11.6).",
            "Under the Classical Linear Model assumptions (MLR.1–MLR.6), each individual coefficient follows a t distribution with n − k − 1 degrees of freedom, while q joint linear restrictions follow F(q, n − k − 1) (Wooldridge, ch. 4; Agresti & Finlay, secs. 11.4 and 11.6)."
          )),
          shiny::p(tr(
            "Quando X₁ e X₂ são muito correlacionados (ρ₁₂ = 0,90), os testes t individuais podem falhar em rejeitar β₁ = 0 e β₂ = 0 isoladamente mesmo quando o teste F conjunto rejeita β₁ = β₂ = 0 com folga.",
            "When X₁ and X₂ are strongly correlated (ρ₁₂ = 0.90), individual t tests may fail to reject β₁ = 0 and β₂ = 0 separately even while the joint F test strongly rejects β₁ = β₂ = 0."
          )),
          shiny::p(shiny::strong(tr("Experimente: ", "Try it: ")), tr(
            "com ρ₁₂ = 0,90 e β₁ = 0,8, β₂ = 0,7, observe os valores-p dos testes t individuais na tabela e compare com o teste F conjunto β₁ = β₂ = 0.",
            "with ρ₁₂ = 0.90 and β₁ = 0.8, β₂ = 0.7, inspect the individual t-test p-values in the table and compare them with the joint F test β₁ = β₂ = 0."
          ))
        )
      ),
      cartao_cuidados(
        tr("Cuidados", "Watch out"),
        stats::setNames(
          list(
            tr(
              "As formas SSR e R² do teste F exigem exatamente as mesmas n observações nos modelos restrito e irrestrito (cuidado com valores ausentes, Wooldridge, Ex. 4.9).",
              "The SSR and R² forms of the F test require the exact same n observations in both restricted and unrestricted models (watch out for missing values, Wooldridge, Ex. 4.9)."
            ),
            tr(
              "R² nunca cai ao incluir variáveis irrelevantes (como X₄ aqui); o R² ajustado penaliza os graus de liberdade, mas só aumenta se |t| > 1.",
              "R² never drops when adding irrelevant variables (like X₄ here); adjusted R² penalizes degrees of freedom, increasing only if |t| > 1."
            )
          ),
          c(tr("Mesma amostra", "Same sample"), tr("R² vs. R² ajustado", "R² vs. adjusted R²"))
        )
      )
    )
  )
}

mod_inferencia_conjunta_server <- function(id, modo) {
  shiny::moduleServer(id, function(input, output, session) {
    semente_rv <- shiny::reactiveVal(2027L)

    shiny::observeEvent(input$sortear, {
      semente_rv(semente_rv() + 1L)
    })

    base_z <- shiny::reactive({
      gerar_base_padrao(300L, 5L, semente_rv())
    })

    params_deb <- shiny::reactive({
      list(
        n = input$n,
        rho_12 = input$rho_12,
        beta1 = input$beta1,
        beta2 = input$beta2,
        beta3 = input$beta3,
        tipo_teste = input$tipo_teste,
        alpha = as.numeric(input$alpha)
      )
    }) |> shiny::debounce(200)

    res <- shiny::reactive({
      p <- params_deb()
      shiny::req(p$n, p$rho_12, p$beta1, p$beta2, p$beta3, p$tipo_teste, p$alpha)
      df <- simular_inferencia_k(
        n = p$n, beta1 = p$beta1, beta2 = p$beta2, beta3 = p$beta3,
        beta4 = 0.0, rho_12 = p$rho_12, sigma = 1.2, base_z = base_z()
      )
      if (p$tipo_teste == "igualdade_12") {
        calcular_teste_f_restricao(df, testar_igualdade = TRUE, alpha = p$alpha)
      } else if (p$tipo_teste == "conjunta_34") {
        calcular_teste_f_restricao(df, excluidas = c("x3", "x4"), testar_igualdade = FALSE, alpha = p$alpha)
      } else {
        calcular_teste_f_restricao(df, excluidas = c("x1", "x2"), testar_igualdade = FALSE, alpha = p$alpha)
      }
    })

    output$vb_f <- shiny::renderText(fmt_num(res()$f_ssr, 3))
    output$vb_p <- shiny::renderText(fmt_p_app(res()$p_val))
    output$vb_r2 <- shiny::renderText(fmt_num(res()$r2_ur, 3))
    output$vb_r2_adj <- shiny::renderText(fmt_num(res()$r2_adj_ur, 3))

    output$grafico_f <- shiny::renderPlot(bg = "transparent", {
      r <- res()
      m <- modo()
      pal <- paleta_modo(m)

      x_max <- max(r$f_crit * 1.6, r$f_ssr * 1.15, 5)
      grade <- sort(unique(c(seq(0.01, x_max, length.out = 300L), r$f_crit)))
      dens <- stats::df(grade, df1 = r$q, df2 = r$df_ur)
      df_curva <- data.frame(x = grade, y = dens, stringsAsFactors = FALSE)
      df_rej <- df_curva[df_curva$x >= r$f_crit, , drop = FALSE]

      decisao <- if (r$rejeita) {
        tr("Rejeita H₀ ao nível α", "Rejects H₀ at level α")
      } else {
        tr("Não rejeita H₀ ao nível α", "Fails to reject H₀ at level α")
      }

      ggplot2::ggplot(df_curva, ggplot2::aes(x = x, y = y)) +
        ggplot2::geom_area(data = df_rej, fill = pal$referencia, alpha = 0.28) +
        ggplot2::geom_line(colour = pal$destaque, linewidth = 1.1) +
        ggplot2::geom_vline(xintercept = r$f_crit, linetype = "dashed", colour = pal$referencia, linewidth = 0.9) +
        ggplot2::geom_vline(xintercept = r$f_ssr, colour = pal$linha, linewidth = 1.1) +
        ggplot2::labs(
          title = sprintf("F(%d, %d) — %s", r$q, r$df_ur, decisao),
          subtitle = sprintf(
            tr("F observado = %s  |  F crítico = %s  |  R² restrito = %s vs. irrestrito = %s",
               "Observed F = %s  |  Critical F = %s  |  Restricted R² = %s vs. unrestricted = %s"),
            fmt_num(r$f_ssr, 3), fmt_num(r$f_crit, 3), fmt_num(r$r2_r, 3), fmt_num(r$r2_ur, 3)
          ),
          x = tr("Estatística F", "F statistic"),
          y = tr("Densidade", "Density"),
          caption = com_cores(tr("Região crítica {referencia_f}; linha {linha_f}: F observado", "{Referencia} critical region; {linha} line: observed F"), m)
        ) +
        tema_grafico(m)
    }, alt = tr(
      "Curva de densidade da distribuição F com a região crítica destacada e linha vertical indicando a estatística F observada.",
      "Density curve of the F distribution with the critical region shaded and a vertical line showing the observed F statistic."
    ))

    output$tabela_inf <- shiny::renderUI({
      r <- res()
      c_df <- r$coefs
      c_df$termo[c_df$termo == "(Intercept)"] <- tr("(Intercepto)", "(Intercept)")
      nivel_ic <- round(100 * (1 - as.numeric(input$alpha)))
      df_out <- data.frame(
        Termo = c_df$termo,
        Est = fmt_num(c_df$estimativa, 3),
        EP = fmt_num(c_df$ep, 3),
        t = fmt_num(c_df$t_val, 3),
        p = fmt_p_app(c_df$p_val),
        IC = fmt_ic(c_df$ic_inf, c_df$ic_sup, 3),
        stringsAsFactors = FALSE
      )
      if (isTRUE(r$testar_igualdade)) {
        t_crit <- stats::qt(1 - as.numeric(input$alpha) / 2, df = r$df_ur)
        linha_rest <- data.frame(
          Termo = tr("Restrição θ = β₁ − β₂", "Restriction θ = β₁ − β₂"),
          Est = fmt_num(r$theta_hat, 3),
          EP = fmt_num(r$ep_theta, 3),
          t = fmt_num(r$t_theta, 3),
          p = fmt_p_app(r$p_val),
          IC = fmt_ic(r$theta_hat - t_crit * r$ep_theta, r$theta_hat + t_crit * r$ep_theta, 3),
          stringsAsFactors = FALSE
        )
        df_out <- rbind(df_out, linha_rest)
      }
      names(df_out) <- c(
        tr("Termo", "Term"),
        tr("Estimativa", "Estimate"),
        tr("EP", "SE"),
        "t",
        tr("Valor-p", "p-value"),
        sprintf(tr("IC %d%%", "%d%% CI"), nivel_ic)
      )
      tabela_html(df_out, c("", "num", "num", "num", "num", "num"))
    })
  })
}
