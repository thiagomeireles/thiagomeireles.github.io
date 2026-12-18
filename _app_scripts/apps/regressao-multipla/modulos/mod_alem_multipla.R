# =============================================================================
# Script:  mod_alem_multipla.R (Aba 4: Para ir além — Dummies/Chow, HC, DAG, Ridge)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-18
#
# Entrada:
#   - _app_scripts/apps/regressao-multipla/modulos/dados.R
# Saída:
#   - UI e server do módulo avançado (variáveis qualitativas e teste de Chow,
#     erros-padrão robustos HC0-HC3, maus controles/colisores e seleção vs Ridge)
# =============================================================================

mod_alem_multipla_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 310,
      shiny::radioButtons(
        ns("topico"),
        tr("Tópico avançado", "Advanced topic"),
        choices = stats::setNames(
          c("chow", "hc", "dag", "ridge"),
          c(
            tr("Dummies, interações e teste de Chow", "Dummies, interactions & Chow test"),
            tr("Erros-padrão robustos (HC₀–HC₃)", "Robust standard errors (HC₀–HC₃)"),
            tr("Bons controles, maus controles e colisor", "Good controls, bad controls & collider"),
            tr("Seleção automática vs. regularização Ridge", "Stepwise selection vs. Ridge shrinkage")
          )
        ),
        selected = "chow"
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == 'chow'", ns("topico")),
        shiny::sliderInput(ns("diff_int"), tr("Diferença de intercepto (δ₀)", "Intercept shift (δ₀)"), min = 0.0, max = 3.0, value = 1.5, step = 0.2),
        shiny::sliderInput(ns("diff_inc"), tr("Diferença de inclinação (δ₁)", "Slope difference (δ₁)"), min = -1.5, max = 1.5, value = 0.8, step = 0.2)
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == 'hc'", ns("topico")),
        shiny::sliderInput(ns("hetero"), tr("Força da heterocedasticidade", "Heteroskedasticity strength"), min = 0.0, max = 2.5, value = 1.5, step = 0.25)
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == 'dag'", ns("topico")),
        shiny::radioButtons(
          ns("tipo_dag"),
          tr("Estrutura causal simulada", "Simulated causal structure"),
          choices = stats::setNames(
            c("bom", "mau_pos_trat", "colisor"),
            c(
              tr("Confundidor pré-tratamento (bom controle)", "Pre-treatment confounder (good control)"),
              tr("Variável pós-tratamento (mau controle)", "Post-treatment variable (bad control)"),
              tr("Colisor D → K ← Y (abre caminho espúrio)", "Collider D → K ← Y (opens spurious path)")
            )
          ),
          selected = "mau_pos_trat"
        )
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == 'ridge'", ns("topico")),
        shiny::sliderInput(ns("lambda"), tr("Penalização Ridge (λ)", "Ridge penalty (λ)"), min = 0.0, max = 30.0, value = 8.0, step = 1.0)
      )
    ),
    bslib::card(
      bslib::card_header(shiny::textOutput(ns("titulo_alem"))),
      bslib::card_body(shiny::plotOutput(ns("grafico_alem"), height = "360px"))
    ),
    bslib::card(
      bslib::card_header(tr("Resultados comparados", "Compared results")),
      bslib::card_body(shiny::uiOutput(ns("tabela_alem")))
    ),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(
          shiny::p(tr(
            "Variáveis qualitativas entram com g − 1 dummies (evitando a armadilha da dummy) e o teste de Chow verifica se intercepto e inclinações diferem em conjunto entre grupos (Wooldridge, cap. 7; Agresti e Finlay, cap. 13). Sob heterocedasticidade, estimadores HC₀–HC₃ mantêm inferência assintoticamente válida sem exigir WLS (Wooldridge, cap. 8; Angrist e Pischke, cap. 8).",
            "Qualitative attributes enter via g − 1 dummies (avoiding the dummy variable trap), and the Chow test checks whether intercepts and slopes differ jointly across groups (Wooldridge, ch. 7; Agresti & Finlay, ch. 13). Under heteroskedasticity, HC₀–HC₃ standard errors keep inference valid without requiring WLS (Wooldridge, ch. 8; Angrist & Pischke, ch. 8)."
          )),
          shiny::p(tr(
            "Na escolha de controles, o momento temporal importa: controlar variáveis pós-tratamento ou colisores gera viés mesmo em experimentos aleatorizados (Angrist e Pischke, seção 3.2.3; McElreath, cap. 6). Já na predição com muitos regressores, seleção automática infla falsos positivos e distorce valores-p, enquanto Ridge encolhe coeficientes de ruído.",
            "When choosing controls, timing matters: conditioning on post-treatment variables or colliders induces bias even in randomized experiments (Angrist & Pischke, sec. 3.2.3; McElreath, ch. 6). In prediction with many regressors, stepwise selection inflates false positives and biases p-values, whereas Ridge shrinks noisy slopes."
          ))
        )
      ),
      cartao_cuidados(
        tr("Cuidados", "Watch out"),
        stats::setNames(
          list(
            tr(
              "Quando Y é binária (0/1), o Modelo de Probabilidade Linear estimado por MQO tem heterocedasticidade inerente e exige erros-padrão robustos (Wooldridge, seção 7.5).",
              "When Y is binary (0/1), the Linear Probability Model estimated by OLS is inherently heteroskedastic and requires robust standard errors (Wooldridge, sec. 7.5)."
            ),
            tr(
              "Valores-p reportados após backward/stepwise não são válidos para inferência (Agresti e Finlay, seção 14.1).",
              "P-values reported after backward/stepwise selection are invalid for inference (Agresti & Finlay, sec. 14.1)."
            )
          ),
          c("LPM", tr("Pós-seleção", "Post-selection"))
        )
      )
    )
  )
}

mod_alem_multipla_server <- function(id, modo) {
  shiny::moduleServer(id, function(input, output, session) {
    params_deb <- shiny::reactive({
      list(
        diff_int = input$diff_int,
        diff_inc = input$diff_inc,
        hetero = input$hetero,
        tipo_dag = input$tipo_dag,
        lambda = input$lambda
      )
    }) |> shiny::debounce(200)

    res_chow <- shiny::reactive({
      p <- params_deb()
      shiny::req(p$diff_int, p$diff_inc)
      simular_chow_dummies(n_g = 60L, diff_int = p$diff_int, diff_inc = p$diff_inc)
    })

    res_hc <- shiny::reactive({
      p <- params_deb()
      shiny::req(p$hetero)
      simular_hc_multipla(n = 120L, hetero = p$hetero)
    })

    res_dag <- shiny::reactive({
      p <- params_deb()
      shiny::req(p$tipo_dag)
      simular_mau_controle(n = 250L, tipo = p$tipo_dag)
    })

    res_ridge <- shiny::reactive({
      p <- params_deb()
      shiny::req(p$lambda)
      simular_selecao_ridge(n = 50L, p = 8L, lambda = p$lambda)
    })

    output$titulo_alem <- shiny::renderText({
      switch(input$topico,
        chow = tr("Regressão por grupos e teste de Chow", "Group regressions and Chow test"),
        hc = tr("Resíduos sob heterocedasticidade e erros-padrão HC₀–HC₃", "Residuals under heteroskedasticity and HC₀–HC₃ standard errors"),
        dag = tr("Efeito estimado de D: sem controle vs. com controle (verdadeiro = 1,0)", "Estimated effect of D: without vs. with control (truth = 1.0)"),
        ridge = tr("Coeficientes verdadeiros vs. MQO, Backward e Ridge", "True coefficients vs. OLS, Backward, and Ridge")
      )
    })

    output$grafico_alem <- shiny::renderPlot(bg = "transparent", {
      m <- modo()
      pal <- paleta_modo(m)
      top <- input$topico

      if (identical(top, "chow")) {
        rc <- res_chow()
        df <- rc$df
        df$grupo <- ifelse(df$d == 1, tr("Grupo D = 1", "Group D = 1"), tr("Grupo D = 0", "Group D = 0"))
        ggplot2::ggplot(df, ggplot2::aes(x = x, y = y, colour = grupo)) +
          ggplot2::geom_point(alpha = 0.72, size = 2.0) +
          ggplot2::geom_smooth(method = "lm", se = FALSE, linewidth = 1.1) +
          ggplot2::scale_colour_manual(values = c(pal$destaque, pal$referencia)) +
          ggplot2::labs(
            title = tr("Diferença estrutural entre dois grupos", "Structural difference between two groups"),
            subtitle = sprintf("F de Chow = %s  (p = %s)", fmt_num(rc$f_chow, 2), fmt_p_app(rc$p_chow)),
            x = "X", y = "Y",
            caption = com_cores(tr("Retas separadas equivalem a Y ~ X + D + X·D ({destaque} vs. {referencia})", "Separate lines equal Y ~ X + D + X·D ({destaque} vs. {referencia})"), m)
          ) +
          tema_grafico(m) +
          ggplot2::theme(legend.position = "bottom", legend.title = ggplot2::element_blank())
      } else if (identical(top, "hc")) {
        rh <- res_hc()
        df <- rh$df
        df$res <- stats::residuals(stats::lm(y ~ x1 + x2, data = df))
        ggplot2::ggplot(df, ggplot2::aes(x = x1, y = res)) +
          ggplot2::geom_hline(yintercept = 0, linetype = "dashed", colour = pal$referencia) +
          ggplot2::geom_point(colour = pal$destaque, alpha = 0.72, size = 2.0) +
          ggplot2::labs(
            title = tr("Dispersão dos resíduos em função de X₁", "Residuals plotted against X₁"),
            subtitle = tr("Amplitude em leque invalida o EP clássico, mas HC₀–HC₃ permanecem consistentes", "Fan-shaped spread invalidates classical SEs while HC₀–HC₃ remain consistent"),
            x = "X₁", y = tr("Resíduo", "Residual"),
            caption = com_cores(tr("Pontos {destaque_f_pl}; linha {referencia_f} em zero", "{Destaque} points; {referencia} zero line"), m)
          ) +
          tema_grafico(m)
      } else if (identical(top, "dag")) {
        rd <- res_dag()
        df_bar <- data.frame(
          modelo = factor(
            c(tr("Sem controle (Y ~ D)", "No control (Y ~ D)"), tr("Com controle (Y ~ D + C)", "With control (Y ~ D + C)")),
            levels = c(tr("Sem controle (Y ~ D)", "No control (Y ~ D)"), tr("Com controle (Y ~ D + C)", "With control (Y ~ D + C)"))
          ),
          est = c(rd$sem_ctrl, rd$com_ctrl),
          ep = c(rd$ep_sem, rd$ep_com),
          stringsAsFactors = FALSE
        )
        ggplot2::ggplot(df_bar, ggplot2::aes(x = modelo, y = est, fill = modelo)) +
          ggplot2::geom_col(width = 0.5, alpha = 0.85) +
          ggplot2::geom_errorbar(ggplot2::aes(ymin = est - 1.96 * ep, ymax = est + 1.96 * ep), width = 0.16, colour = pal$linha) +
          ggplot2::geom_hline(yintercept = rd$beta_verdadeiro, linetype = "dashed", colour = pal$referencia, linewidth = 1.0) +
          ggplot2::scale_fill_manual(values = c(pal$destaque, pal$apoio)) +
          ggplot2::labs(
            title = rd$nome_ctrl,
            subtitle = sprintf(tr("Verdadeiro β = 1,0  |  Sem controle = %s  |  Com controle = %s",
                                  "True β = 1.0  |  No control = %s  |  With control = %s"),
                               fmt_num(rd$sem_ctrl, 3), fmt_num(rd$com_ctrl, 3)),
            x = NULL, y = tr("Estimativa (±1,96 EP)", "Estimate (±1.96 SE)"),
            caption = com_cores(tr("Linha {referencia_f} tracejada marca o efeito causal verdadeiro (1,0)", "Dashed {referencia} line marks the true causal effect (1.0)"), m)
          ) +
          tema_grafico(m) +
          ggplot2::theme(legend.position = "none")
      } else {
        rr <- res_ridge()
        df_l <- rbind(
          data.frame(variavel = rr$variavel, metodo = tr("Verdadeiro", "True"), valor = rr$verdadeiro, stringsAsFactors = FALSE),
          data.frame(variavel = rr$variavel, metodo = tr("MQO", "OLS"), valor = rr$mqo, stringsAsFactors = FALSE),
          data.frame(variavel = rr$variavel, metodo = tr("Backward (α = 0,05)", "Backward (α = 0.05)"), valor = rr$backward, stringsAsFactors = FALSE),
          data.frame(variavel = rr$variavel, metodo = "Ridge", valor = rr$ridge, stringsAsFactors = FALSE)
        )
        df_l$metodo <- factor(df_l$metodo, levels = unique(df_l$metodo))
        ggplot2::ggplot(df_l, ggplot2::aes(x = variavel, y = valor, fill = metodo)) +
          ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.75), width = 0.7) +
          ggplot2::scale_fill_manual(values = cores_viridis(4L, m)) +
          ggplot2::labs(
            title = tr("Ridge vs. seleção Backward (x₃..x₈ = ruído)", "Ridge vs. Backward selection (x₃..x₈ = noise)"),
            subtitle = sprintf("λ = %s", fmt_num(params_deb()$lambda, 1)),
            x = tr("Regressor", "Regressor"), y = tr("Coeficiente", "Coefficient"),
            caption = tr("Sinal verdadeiro: x₁ = 0,8 e x₂ = −0,6; x₃..x₈ são ruído puro", "True signal: x₁ = 0.8 and x₂ = −0.6; x₃..x₈ are pure noise")
          ) +
          tema_grafico(m) +
          ggplot2::theme(legend.position = "bottom", legend.title = ggplot2::element_blank())
      }
    }, alt = tr(
      "Gráfico comparativo do tópico avançado selecionado (Chow, erros robustos HC, DAG/controles ou Ridge).",
      "Comparative chart for the selected advanced topic (Chow, HC robust SEs, DAG/controls, or Ridge)."
    ))

    output$tabela_alem <- shiny::renderUI({
      top <- input$topico
      if (identical(top, "chow")) {
        rc <- res_chow()
        tab <- as.data.frame(summary(rc$mod_full)$coefficients)
        termos <- rownames(tab)
        termos[termos == "(Intercept)"] <- tr("(Intercepto)", "(Intercept)")
        df_out <- data.frame(
          Termo = termos,
          Est = fmt_num(tab$Estimate, 3),
          EP = fmt_num(tab$`Std. Error`, 3),
          p = fmt_p_app(tab$`Pr(>|t|)`),
          stringsAsFactors = FALSE
        )
        names(df_out) <- c(tr("Termo", "Term"), tr("Estimativa", "Estimate"), tr("EP", "SE"), tr("Valor-p", "p-value"))
        tabela_html(df_out, c("", "num", "num", "num"))
      } else if (identical(top, "hc")) {
        tb <- res_hc()$tabela
        tb$termo[tb$termo == "(Intercept)"] <- tr("(Intercepto)", "(Intercept)")
        df_out <- data.frame(
          Termo = tb$termo,
          Est = fmt_num(tb$estimativa, 3),
          MQO = fmt_num(tb$MQO, 3),
          HC0 = fmt_num(tb$HC0, 3),
          HC1 = fmt_num(tb$HC1, 3),
          HC2 = fmt_num(tb$HC2, 3),
          HC3 = fmt_num(tb$HC3, 3),
          stringsAsFactors = FALSE
        )
        names(df_out)[1:3] <- c(tr("Termo", "Term"), tr("Estimativa", "Estimate"), tr("MQO", "OLS"))
        tabela_html(df_out, c("", rep("num", 6)))
      } else if (identical(top, "dag")) {
        rd <- res_dag()
        df_out <- data.frame(
          Modelo = c(tr("Sem controle (Y ~ D)", "No control (Y ~ D)"), tr("Com controle (Y ~ D + C)", "With control (Y ~ D + C)")),
          Est = fmt_num(c(rd$sem_ctrl, rd$com_ctrl), 4),
          EP = fmt_num(c(rd$ep_sem, rd$ep_com), 4),
          Vies = fmt_num(c(rd$sem_ctrl - rd$beta_verdadeiro, rd$com_ctrl - rd$beta_verdadeiro), 4),
          stringsAsFactors = FALSE
        )
        names(df_out) <- c(tr("Especificação", "Specification"), tr("Estimativa", "Estimate"), tr("EP", "SE"), tr("Viés (β̂ − 1)", "Bias (β̂ − 1)"))
        tabela_html(df_out, c("", "num", "num", "num"))
      } else {
        rr <- res_ridge()
        df_out <- data.frame(
          Var = rr$variavel,
          Verd = fmt_num(rr$verdadeiro, 2),
          MQO = fmt_num(rr$mqo, 3),
          Back = fmt_num(rr$backward, 3),
          Ridge = fmt_num(rr$ridge, 3),
          stringsAsFactors = FALSE
        )
        names(df_out) <- c(tr("Variável", "Variable"), tr("Verdadeiro", "True"), tr("MQO", "OLS"), "Backward", "Ridge")
        tabela_html(df_out, c("", "num", "num", "num", "num"))
      }
    })
  })
}
