# =============================================================================
# Script:  mod_multicolinearidade_diag.R (Aba 3: Multicolinearidade e diagnóstico)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-18
#
# Entrada:
#   - _app_scripts/apps/regressao-multipla/modulos/dados.R
# Saída:
#   - UI e server do módulo de multicolinearidade (VIF e elipse amostral),
#     diagnóstico de alavancagem/influência e termos quadráticos/interações
# =============================================================================

mod_multicolinearidade_diag_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 310,
      shiny::radioButtons(
        ns("submodo"),
        tr("Foco da aba", "Tab focus"),
        choices = stats::setNames(
          c("vif", "influencia", "nao_linear"),
          c(
            tr("Multicolinearidade e VIF", "Multicollinearity and VIF"),
            tr("Alavancagem e distância de Cook", "Leverage and Cook's distance"),
            tr("Quadrática, interação e centragem", "Quadratic, interaction & centering")
          )
        ),
        selected = "vif"
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] != 'nao_linear'", ns("submodo")),
        shiny::sliderInput(
          ns("n"), tr("Tamanho da amostra (n)", "Sample size (n)"),
          min = 30L, max = 180L, value = 60L, step = 10L
        ),
        shiny::sliderInput(
          ns("rho_12"), tr("Correlação entre X₁ e X₂ (ρ₁₂)", "Correlation between X₁ and X₂ (ρ₁₂)"),
          min = 0.0, max = 0.98, value = 0.88, step = 0.02
        )
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == 'influencia'", ns("submodo")),
        shiny::checkboxInput(ns("incluir_inf"), tr("Incluir ponto discrepante", "Include discrepant point"), value = TRUE),
        shiny::sliderInput(
          ns("x_inf"), tr("Posição X₁ do ponto (alavancagem)", "Point X₁ position (leverage)"),
          min = 0.0, max = 5.0, value = 3.5, step = 0.25
        ),
        shiny::sliderInput(
          ns("y_inf"), tr("Valor Y do ponto", "Point Y value"),
          min = -6.0, max = 10.0, value = 0.0, step = 0.5
        )
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == 'nao_linear'", ns("submodo")),
        shiny::sliderInput(
          ns("b2_quad"), tr("Curvatura quadrática (β₂ de X₁²)", "Quadratic curvature (β₂ of X₁²)"),
          min = -1.5, max = 1.5, value = -0.7, step = 0.1
        ),
        shiny::sliderInput(
          ns("b3_int"), tr("Interação (β₃ de X₁·X₂)", "Interaction (β₃ of X₁·X₂)"),
          min = -1.5, max = 1.5, value = 0.6, step = 0.1
        ),
        shiny::checkboxInput(ns("centrar"), tr("Centrar X₁ e X₂ pela média", "Mean-center X₁ and X₂"), value = FALSE)
      )
    ),
    bslib::layout_columns(
      col_widths = c(4, 4, 4),
      bslib::value_box(
        title = tr("VIF de X₁ / X₂", "VIF of X₁ / X₂"),
        value = shiny::textOutput(ns("vb_vif")),
        theme = "primary"
      ),
      bslib::value_box(
        title = tr("R² do modelo", "Model R²"),
        value = shiny::textOutput(ns("vb_r2")),
        theme = "info"
      ),
      bslib::value_box(
        title = tr("Corte de alavancagem / máx Cook", "Leverage cutoff / max Cook"),
        value = shiny::textOutput(ns("vb_diag")),
        theme = "primary"
      )
    ),
    bslib::card(
      bslib::card_header(shiny::textOutput(ns("titulo_grafico"))),
      bslib::card_body(shiny::plotOutput(ns("grafico_diag"), height = "370px"))
    ),
    bslib::card(
      bslib::card_header(tr("Resumo numérico", "Numerical summary")),
      bslib::card_body(shiny::uiOutput(ns("tabela_diag")))
    ),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(
          shiny::p(tr(
            "O Fator de Inflação da Variância VIFⱼ = 1 / (1 − Rⱼ²) mede quanto a variância de β̂ⱼ cresce pela correlação linear entre os regressores (Wooldridge, eq. 3.51; Agresti e Finlay, seção 14.3). Alta colinearidade alonga a elipse de confiança de (β̂₁, β̂₂), mas não gera viés.",
            "The Variance Inflation Factor VIFⱼ = 1 / (1 − Rⱼ²) measures how much the variance of β̂ⱼ inflates due to linear correlation among regressors (Wooldridge, eq. 3.51; Agresti & Finlay, sec. 14.3). High collinearity stretches the confidence ellipse of (β̂₁, β̂₂), without causing bias."
          )),
          shiny::p(tr(
            "Na análise de influência, pontos com alta alavancagem (hᵢᵢ > 3p/n) e resíduo estudentizado grande (|rᵢ| > 3) distorcem os coeficientes estimados (distância de Cook e DFBETAS, Agresti e Finlay, seção 14.2). Em modelos quadráticos ou com interação, centrar Xᵢ − X̄ᵢ reduz o VIF artificial sem alterar a curvatura ou β̂₃.",
            "In influence diagnostics, points with high leverage (hᵢᵢ > 3p/n) and large studentized residuals (|rᵢ| > 3) distort estimated slopes (Cook's distance and DFBETAS, Agresti & Finlay, sec. 14.2). In quadratic or interaction models, mean-centering Xᵢ − X̄ᵢ reduces artificial VIF without changing curvature or β̂₃."
          ))
        )
      ),
      cartao_cuidados(
        tr("Cuidados", "Watch out"),
        stats::setNames(
          list(
            tr(
              "Remover um controle importante apenas por VIF > 10 pode introduzir viés de variável omitida; se o foco é outro regressor, VIF alto entre controles não prejudica β̂₁ (Wooldridge, seção 3.4).",
              "Dropping an important control solely because VIF > 10 can introduce omitted variable bias; if another regressor is the focus, high VIF among controls does not harm β̂₁ (Wooldridge, sec. 3.4)."
            ),
            tr(
              "Amostra pequena (SSTⱼ pequeno) infla o erro-padrão exatamente como Rⱼ² alto (Wooldridge, seção 3.4).",
              "Small sample size (small SSTⱼ) inflates standard errors in the exact same way as high Rⱼ² (Wooldridge, sec. 3.4)."
            )
          ),
          c("VIF > 10", tr("Micronumerosidade", "Micronumerosity"))
        )
      )
    )
  )
}

mod_multicolinearidade_diag_server <- function(id, modo) {
  shiny::moduleServer(id, function(input, output, session) {
    base_z <- shiny::reactive(gerar_base_padrao(200L, 4L, 2028L))
    base_quad <- shiny::reactive(gerar_base_padrao(200L, 3L, 2030L))

    params_vif_deb <- shiny::reactive({
      list(
        submodo = input$submodo,
        n = input$n,
        rho_12 = input$rho_12,
        incluir_inf = input$incluir_inf,
        x_inf = input$x_inf,
        y_inf = input$y_inf
      )
    }) |> shiny::debounce(200)

    params_elipse_deb <- shiny::reactive({
      list(n = input$n, rho_12 = input$rho_12)
    }) |> shiny::debounce(200)

    params_quad_deb <- shiny::reactive({
      list(b2_quad = input$b2_quad, b3_int = input$b3_int, centrar = input$centrar)
    }) |> shiny::debounce(200)

    res_vif_diag <- shiny::reactive({
      p <- params_vif_deb()
      shiny::req(p$n, p$rho_12)
      df <- simular_vif_diag(
        n = p$n, rho_12 = p$rho_12, sigma = 1.0,
        x_inf = p$x_inf, y_inf = p$y_inf,
        incluir_inf = identical(p$submodo, "influencia") && isTRUE(p$incluir_inf),
        base_z = base_z()
      )
      calcular_vif_e_diag(df)
    })

    res_elipse <- shiny::reactive({
      p <- params_elipse_deb()
      shiny::req(p$n, p$rho_12)
      simular_elipse_vif(n = p$n, rho_12 = p$rho_12, sigma = 1.0, n_rep = 200L)
    })

    res_quad <- shiny::reactive({
      p <- params_quad_deb()
      shiny::req(p$b2_quad, p$b3_int)
      ajustar_quad_interacao(
        n = 100L, b1 = 2.0, b2 = p$b2_quad, b3 = p$b3_int,
        centrar = isTRUE(p$centrar), base_z = base_quad()
      )
    })

    output$vb_vif <- shiny::renderText({
      if (identical(input$submodo, "nao_linear")) {
        tab <- res_quad()$tabela
        sprintf("%s / %s", fmt_num(tab$vif[2L], 2), fmt_num(tab$vif[3L], 2))
      } else {
        v <- res_vif_diag()$vifs
        fmt_num(v$vif[1L], 2)
      }
    })

    output$vb_r2 <- shiny::renderText({
      if (identical(input$submodo, "nao_linear")) fmt_num(res_quad()$r2, 3) else fmt_num(res_vif_diag()$r2, 3)
    })

    output$vb_diag <- shiny::renderText({
      r <- res_vif_diag()
      sprintf("%s / %s", fmt_num(r$h_corte, 3), fmt_num(max(r$diag$cook_d), 3))
    })

    output$titulo_grafico <- shiny::renderText({
      switch(input$submodo,
        vif = tr("Distribuição amostral conjunta de (β̂₁, β̂₂) em 200 réplicas", "Joint sampling distribution of (β̂₁, β̂₂) across 200 replications"),
        influencia = tr("Alavancagem (hᵢᵢ) vs. resíduo estudentizado e distância de Cook", "Leverage (hᵢᵢ) vs. studentized residual and Cook's distance"),
        nao_linear = tr("Superfície quadrática e interação (X₁ vs. Y ajustado)", "Quadratic and interaction fit (X₁ vs. fitted Y)")
      )
    })

    output$grafico_diag <- shiny::renderPlot(bg = "transparent", {
      m <- modo()
      pal <- paleta_modo(m)
      sub <- input$submodo

      if (identical(sub, "vif")) {
        el <- res_elipse()
        ggplot2::ggplot(el, ggplot2::aes(x = b1, y = b2)) +
          ggplot2::geom_point(colour = pal$destaque, alpha = 0.65, size = 2.0) +
          ggplot2::annotate("point", x = 1.0, y = 1.0, colour = pal$referencia, size = 4.0, shape = 18) +
          ggplot2::geom_abline(intercept = 2.0, slope = -1.0, linetype = "dashed", colour = pal$apoio, linewidth = 0.9) +
          ggplot2::labs(
            title = tr("Elipse de (b₁, b₂) sob colinearidade", "Sampling ellipse of (b₁, b₂) under collinearity"),
            subtitle = sprintf(
              tr("ρ₁₂ = %s  |  VIF = %s  |  β₁ + β₂ = 2 permanece bem estimado",
                 "ρ₁₂ = %s  |  VIF = %s  |  β₁ + β₂ = 2 remains tightly estimated"),
              fmt_num(input$rho_12, 2), fmt_num(res_vif_diag()$vifs$vif[1L], 2)
            ),
            x = expression(hat(beta)[1]), y = expression(hat(beta)[2]),
            caption = com_cores(tr("Losango {referencia} = verdadeiro (1, 1); tracejado {apoio}: b₁ + b₂ = 2", "{Referencia} diamond = truth (1, 1); {apoio} dashed: b₁ + b₂ = 2"), m)
          ) +
          tema_grafico(m)
      } else if (identical(sub, "influencia")) {
        r <- res_vif_diag()
        d <- r$diag
        ggplot2::ggplot(d, ggplot2::aes(x = h_ii, y = r_stud, size = cook_d)) +
          ggplot2::geom_hline(yintercept = c(-3, 0, 3), linetype = c("dashed", "solid", "dashed"), colour = pal$secundario) +
          ggplot2::geom_vline(xintercept = r$h_corte, linetype = "dashed", colour = pal$referencia) +
          ggplot2::geom_point(ggplot2::aes(colour = influente), alpha = 0.8) +
          ggplot2::scale_colour_manual(values = c("FALSE" = pal$destaque, "TRUE" = pal$referencia)) +
          ggplot2::scale_size_continuous(range = c(1.8, 7.0)) +
          ggplot2::guides(colour = "none", size = "none") +
          ggplot2::labs(
            title = tr("Alavancagem vs. resíduo estudentizado", "Leverage vs. studentized residual"),
            subtitle = sprintf(tr("Corte 3p/n = %s  |  Máx Cook D = %s", "Cutoff 3p/n = %s  |  Max Cook's D = %s"),
                               fmt_num(r$h_corte, 3), fmt_num(max(d$cook_d), 3)),
            x = tr("Alavancagem (hᵢᵢ)", "Leverage (hᵢᵢ)"),
            y = tr("Resíduo estudentizado (rᵢ)", "Studentized residual (rᵢ)"),
            caption = com_cores(tr("Tamanho proporcional à distância de Cook; ponto {referencia}: discrepante", "Size proportional to Cook's D; {referencia} point: discrepant"), m)
          ) +
          tema_grafico(m)
      } else {
        rq <- res_quad()
        d <- rq$df
        d$grupo_x2 <- ifelse(d$x2 >= stats::median(d$x2), tr("X₂ alto", "High X₂"), tr("X₂ baixo", "Low X₂"))
        ggplot2::ggplot(d, ggplot2::aes(x = x1, y = y, colour = grupo_x2)) +
          ggplot2::geom_point(alpha = 0.72, size = 2.0) +
          ggplot2::geom_smooth(method = "lm", formula = y ~ stats::poly(x, 2, raw = TRUE), se = FALSE, linewidth = 1.1) +
          ggplot2::scale_colour_manual(values = c(pal$destaque, pal$referencia)) +
          ggplot2::labs(
            title = tr("Curvatura quadrática e interação por faixa de X₂", "Quadratic curvature and interaction by X₂ level"),
            subtitle = if (is.finite(rq$vertice)) sprintf(tr("Vértice estimado = %s", "Estimated vertex = %s"), fmt_num(rq$vertice, 2)) else "",
            x = "X₁", y = "Y",
            caption = com_cores(tr("Cores por mediana de X₂ ({destaque} vs. {referencia}); centragem não muda o ajuste", "Colors by median of X₂ ({destaque} vs. {referencia}); centering preserves fit"), m)
          ) +
          tema_grafico(m) +
          ggplot2::theme(legend.position = "bottom", legend.title = ggplot2::element_blank())
      }
    }, alt = tr(
      "Gráfico diagnóstico de multicolinearidade, influência ou curvatura não linear conforme a seleção.",
      "Diagnostic plot of multicollinearity, influence, or nonlinear curvature according to the selection."
    ))

    output$tabela_diag <- shiny::renderUI({
      if (identical(input$submodo, "nao_linear")) {
        tab <- res_quad()$tabela
        tab$termo[tab$termo == "(Intercept)"] <- tr("(Intercepto)", "(Intercept)")
        df_out <- data.frame(
          Termo = tab$termo,
          Est = fmt_num(tab$estimativa, 3),
          EP = fmt_num(tab$ep, 3),
          p = fmt_p_app(tab$p_val),
          VIF = ifelse(is.na(tab$vif), "—", fmt_num(tab$vif, 2)),
          stringsAsFactors = FALSE
        )
        names(df_out) <- c(tr("Termo", "Term"), tr("Estimativa", "Estimate"), tr("EP", "SE"), tr("Valor-p", "p-value"), "VIF")
        tabela_html(df_out, c("", "num", "num", "num", "num"))
      } else {
        v <- res_vif_diag()$vifs
        df_out <- data.frame(
          Var = v$variavel,
          Est = fmt_num(v$beta_hat, 3),
          EP = fmt_num(v$ep, 3),
          p = fmt_p_app(v$p_val),
          R2_j = fmt_num(v$r2_j, 3),
          VIF = fmt_num(v$vif, 2),
          stringsAsFactors = FALSE
        )
        names(df_out) <- c(tr("Variável", "Variable"), tr("Estimativa", "Estimate"), tr("EP", "SE"), tr("Valor-p", "p-value"), "R²ⱼ", "VIF")
        tabela_html(df_out, c("", "num", "num", "num", "num", "num"))
      }
    })
  })
}
