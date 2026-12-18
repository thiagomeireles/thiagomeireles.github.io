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
            "O Fator de Inflação da Variância VIFⱼ = 1 / (1 − Rⱼ²) mede quanto a variância de β̂ⱼ cresce pela correlação linear entre os regressores (Wooldridge, eq. 3.51 e p. 98; Agresti e Finlay, seção 14.3). Colinearidade alta alonga a nuvem de (β̂₁, β̂₂) ao longo de uma diagonal, mas não gera viés. Com correlação positiva entre X₁ e X₂, as estimativas andam em sentidos opostos e a soma β̂₁ + β̂₂ continua precisa (McElreath, seção 6.1.1).",
            "The Variance Inflation Factor VIFⱼ = 1 / (1 − Rⱼ²) measures how much the variance of β̂ⱼ inflates due to linear correlation among regressors (Wooldridge, eq. 3.51 and p. 98; Agresti & Finlay, sec. 14.3). High collinearity stretches the cloud of (β̂₁, β̂₂) along a diagonal without causing bias. With positively correlated X₁ and X₂, the estimates move in opposite directions and the sum β̂₁ + β̂₂ stays precise (McElreath, sec. 6.1.1)."
          )),
          shiny::p(tr(
            "Na análise de influência, um ponto pesa nas estimativas quando combina alavancagem alta (hᵢᵢ > 3p/n, com p parâmetros contando o intercepto) com resíduo estudentizado grande (|rᵢ| acima de cerca de 3); só um dos dois não basta. A distância de Cook resume o efeito em todos os valores ajustados e o DFBETAS padronizado acima de 1 aponta influência num coeficiente (Agresti e Finlay, seção 14.2). Em modelos quadráticos ou com interação, centrar Xᵢ − X̄ᵢ reduz o VIF artificial sem alterar a curvatura, a interação, o ajuste nem o vértice (Agresti e Finlay, seções 11.5 e 14.3).",
            "In influence diagnostics, a point weighs on the estimates when it combines high leverage (hᵢᵢ > 3p/n, with p parameters including the intercept) with a large studentized residual (|rᵢ| above about 3); either one alone is not enough. Cook's distance summarizes the effect on all fitted values, and a standardized DFBETAS above 1 flags influence on one coefficient (Agresti & Finlay, sec. 14.2). In quadratic or interaction models, mean-centering Xᵢ − X̄ᵢ reduces artificial VIF without changing the curvature, the interaction, the fit or the vertex (Agresti & Finlay, secs. 11.5 and 14.3)."
          ))
        )
      ),
      cartao_cuidados(
        tr("Cuidados", "Watch out"),
        stats::setNames(
          list(
            tr(
              "O corte 10 é convenção, não teste (Wooldridge, p. 98). Remover um controle importante só por VIF alto pode introduzir viés de variável omitida; se o interesse está em X₁, o VIF dos controles pode ser ignorado (Wooldridge, seção 3.4; Agresti e Finlay, seção 14.3).",
              "The cutoff of 10 is a convention, not a test (Wooldridge, p. 98). Dropping an important control only because of a high VIF can introduce omitted variable bias; if X₁ is the focus, the controls' VIFs can be ignored (Wooldridge, sec. 3.4; Agresti & Finlay, sec. 14.3)."
            ),
            tr(
              "Pela eq. 3.51, Var(β̂ⱼ) = σ² / [SSTⱼ(1 − Rⱼ²)]: amostra pequena (SSTⱼ pequeno) infla a variância do mesmo modo que Rⱼ² alto (Wooldridge, seção 3.4).",
              "By eq. 3.51, Var(β̂ⱼ) = σ² / [SSTⱼ(1 − Rⱼ²)]: a small sample (small SSTⱼ) inflates the variance just as a high Rⱼ² does (Wooldridge, sec. 3.4)."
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
        vif_x1 <- tab$vif[tab$termo %in% c("x1", "u1")]
        vif_x2 <- tab$vif[tab$termo %in% c("x2", "u2")]
      } else {
        v <- res_vif_diag()$vifs
        vif_x1 <- v$vif[v$variavel == "x1"]
        vif_x2 <- v$vif[v$variavel == "x2"]
      }
      sprintf("%s / %s", fmt_num(vif_x1, 2), fmt_num(vif_x2, 2))
    })

    output$vb_r2 <- shiny::renderText({
      if (identical(input$submodo, "nao_linear")) fmt_num(res_quad()$r2, 3) else fmt_num(res_vif_diag()$r2, 3)
    })

    output$vb_diag <- shiny::renderText({
      if (identical(input$submodo, "nao_linear")) return("—")
      r <- res_vif_diag()
      sprintf("%s / %s", fmt_num(r$h_corte, 3), fmt_num(max(r$diag$cook_d), 3))
    })

    output$titulo_grafico <- shiny::renderText({
      switch(input$submodo,
        vif = tr("Distribuição amostral conjunta de (β̂₁, β̂₂) em 200 réplicas", "Joint sampling distribution of (β̂₁, β̂₂) across 200 replications"),
        influencia = tr("Alavancagem (hᵢᵢ) vs. resíduo estudentizado e distância de Cook", "Leverage (hᵢᵢ) vs. studentized residual and Cook's distance"),
        nao_linear = tr("Curvas ajustadas pelo modelo quadrático com interação", "Fitted curves from the quadratic model with interaction")
      )
    })

    output$grafico_diag <- shiny::renderPlot(bg = "transparent", {
      m <- modo()
      pal <- paleta_modo(m)
      sub <- input$submodo

      if (identical(sub, "vif")) {
        el <- res_elipse()
        rho_txt <- fmt_num(params_elipse_deb()$rho_12, 2)
        vif_txt <- fmt_num(attr(el, "vif"), 2)
        dp_b1 <- fmt_num(stats::sd(el$b1), 3)
        dp_soma <- fmt_num(stats::sd(el$soma), 3)
        legenda <- com_cores(tr("Losango {referencia} = verdadeiro (1, 1); tracejado {apoio}: ", "{Referencia} diamond = truth (1, 1); {apoio} dashed: "), m)
        ggplot2::ggplot(el, ggplot2::aes(x = b1, y = b2)) +
          ggplot2::geom_point(colour = pal$destaque, alpha = 0.65, size = 2.0) +
          ggplot2::geom_abline(intercept = 2.0, slope = -1.0, linetype = "dashed", colour = pal$apoio, linewidth = 0.9) +
          ggplot2::annotate("point", x = 1.0, y = 1.0, colour = pal$fundo, size = 8.0, shape = 18) +
          ggplot2::annotate("point", x = 1.0, y = 1.0, colour = pal$referencia, size = 6.0, shape = 18) +
          ggplot2::labs(
            title = tr(
              quote(bold("Elipse de (" * b[1] * ", " * b[2] * ") sob colinearidade")),
              quote(bold("Sampling ellipse of (" * b[1] * ", " * b[2] * ") under collinearity"))
            ),
            subtitle = tr(
              bquote(rho[12] == .(rho_txt) * "  |  VIF = " * .(vif_txt) * "  |  DP(" * b[1] * ") = " * .(dp_b1) * ", DP(" * b[1] + b[2] * ") = " * .(dp_soma)),
              bquote(rho[12] == .(rho_txt) * "  |  VIF = " * .(vif_txt) * "  |  SD(" * b[1] * ") = " * .(dp_b1) * ", SD(" * b[1] + b[2] * ") = " * .(dp_soma))
            ),
            x = expression(hat(beta)[1]), y = expression(hat(beta)[2]),
            caption = bquote(.(legenda) * b[1] + b[2] == 2)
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
            x = tr(quote("Alavancagem (" * h[ii] * ")"), quote("Leverage (" * h[ii] * ")")),
            y = tr(quote("Resíduo estudentizado (" * r[i] * ")"), quote("Studentized residual (" * r[i] * ")")),
            caption = com_cores(tr("Tamanho proporcional à distância de Cook; ponto {referencia}: discrepante", "Size proportional to Cook's D; {referencia} point: discrepant"), m)
          ) +
          tema_grafico(m)
      } else {
        rq <- res_quad()
        niveis_x2 <- c("baixo", "alto")
        rotulos_x2 <- tr(expression(X[2] ~ "baixo", X[2] ~ "alto"), expression("Low" ~ X[2], "High" ~ X[2]))
        d <- rq$df
        d$grupo <- factor(d$grupo, levels = niveis_x2)
        cv <- rq$curvas
        cv$grupo <- factor(cv$grupo, levels = niveis_x2)
        vertice_txt <- fmt_num(rq$vertice, 2)
        resto_legenda <- com_cores(tr(" de cada metade ({destaque} vs. {referencia})", " of each half ({destaque} vs. {referencia})"), m)
        ggplot2::ggplot(d, ggplot2::aes(x = x1, y = y, colour = grupo)) +
          ggplot2::geom_point(alpha = 0.6, size = 2.0) +
          ggplot2::geom_line(data = cv, ggplot2::aes(x = x1, y = y_hat), linewidth = 1.2) +
          ggplot2::scale_colour_manual(
            values = stats::setNames(c(pal$destaque, pal$referencia), niveis_x2),
            breaks = niveis_x2, labels = rotulos_x2
          ) +
          ggplot2::labs(
            title = tr(
              quote(bold("Curvatura quadrática e interação por faixa de " * X[2])),
              quote(bold("Quadratic curvature and interaction by " * X[2] * " level"))
            ),
            subtitle = if (is.finite(rq$vertice)) {
              tr(
                bquote("Vértice com " * X[2] * " na média = " * .(vertice_txt) * " (igual com ou sem centragem)"),
                bquote("Vertex with " * X[2] * " at its mean = " * .(vertice_txt) * " (same with or without centering)")
              )
            } else "",
            x = quote(X[1]), y = "Y",
            caption = tr(
              bquote("Curvas do modelo na média de " * X[2] * .(resto_legenda)),
              bquote("Model curves at the mean " * X[2] * .(resto_legenda))
            )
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
      } else if (identical(input$submodo, "influencia")) {
        r <- res_vif_diag()
        d <- r$diag[order(-r$diag$cook_d), , drop = FALSE][seq_len(min(5L, nrow(r$diag))), , drop = FALSE]
        df_out <- data.frame(
          Obs = ifelse(d$influente, paste0(d$id, " *"), as.character(d$id)),
          h = fmt_num(d$h_ii, 3),
          r = fmt_num(d$r_stud, 2),
          Cook = fmt_num(d$cook_d, 3),
          DFB = fmt_num(d$dfb_max, 2),
          stringsAsFactors = FALSE
        )
        names(df_out) <- c(
          tr("Obs. (* = discrepante)", "Obs. (* = discrepant)"), "hᵢᵢ",
          tr("rᵢ estudentizado", "Studentized rᵢ"), "Cook D",
          tr("Máx |DFBETAS|", "Max |DFBETAS|")
        )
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
