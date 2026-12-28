# =============================================================================
# Script:  mod_alem_series.R (Aba 4: Para ir além — Cointegração, ARCH e previsão)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-28
#
# Entrada:
#   - _app_scripts/apps/series-temporais/modulos/dados.R
# Saída:
#   - UI e server do menu "Para ir além" (cointegração/ECM, ARCH(1) e previsão)
# =============================================================================

mod_alem_series_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 310,
      shiny::radioButtons(
        ns("submodo"),
        tr("Tópico avançado", "Advanced topic"),
        choices = stats::setNames(
          c("coint", "arch", "prev"),
          c(
            tr("Cointegração e ECM", "Cointegration & ECM"),
            tr("Volatilidade ARCH(1)", "ARCH(1) volatility"),
            tr("Previsão fora da amostra", "Out-of-sample forecast")
          )
        ),
        selected = "coint"
      ),
      shiny::conditionalPanel(
        condition = "input.submodo == 'coint'",
        ns = ns,
        shiny::checkboxInput(ns("cointegrada"), tr("Séries cointegradas (equilíbrio comum)", "Cointegrated series (common equilibrium)"), value = TRUE),
        shiny::sliderInput(
          ns("delta_ecm"), tr("Velocidade de ajuste (δ < 0)", "Adjustment speed (δ < 0)"),
          min = -0.80, max = -0.05, value = -0.35, step = 0.05
        )
      ),
      shiny::conditionalPanel(
        condition = "input.submodo == 'arch'",
        ns = ns,
        shiny::sliderInput(
          ns("alpha1"), tr("Persistência da variância (α₁)", "Variance persistence (α₁)"),
          min = 0.0, max = 0.90, value = 0.75, step = 0.05
        )
      ),
      shiny::conditionalPanel(
        condition = "input.submodo == 'prev'",
        ns = ns,
        shiny::sliderInput(
          ns("h_prev"), tr("Horizonte de previsão (h)", "Forecast horizon (h)"),
          min = 4L, max = 20L, value = 12L, step = 2L
        ),
        shiny::sliderInput(
          ns("rho_prev"), tr("Persistência AR(1) (ρ)", "AR(1) persistence (ρ)"),
          min = 0.0, max = 0.90, value = 0.75, step = 0.05
        )
      ),
      shiny::sliderInput(
        ns("n"), tr("Tamanho da série (n)", "Series length (n)"),
        min = 60L, max = 220L, value = 120L, step = 20L
      ),
      shiny::actionButton(ns("sortear"), tr("Nova simulação", "New simulation"), class = "btn-outline-primary w-100")
    ),
    bslib::layout_columns(
      col_widths = c(3, 3, 3, 3),
      bslib::value_box(
        title = shiny::textOutput(ns("tit_vb1")),
        value = shiny::textOutput(ns("vb1")),
        theme = "info"
      ),
      bslib::value_box(
        title = shiny::textOutput(ns("tit_vb2")),
        value = shiny::textOutput(ns("vb2")),
        theme = "primary"
      ),
      bslib::value_box(
        title = shiny::textOutput(ns("tit_vb3")),
        value = shiny::textOutput(ns("vb3")),
        theme = "info"
      ),
      bslib::value_box(
        title = shiny::textOutput(ns("tit_vb4")),
        value = shiny::textOutput(ns("vb4")),
        theme = "primary"
      )
    ),
    bslib::card(
      bslib::card_header(shiny::textOutput(ns("tit_grafico"))),
      bslib::card_body(shiny::plotOutput(ns("grafico_alem"), height = "370px"))
    ),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(
          shiny::p(tr(
            "Duas séries I(1) são cointegradas quando existe β ≠ 0 tal que sₜ = yₜ − βxₜ seja estacionária I(0) (Engle e Granger, 1987; Wooldridge, seção 18.4). Nesse caso, a regressão em nível não é espúria e a dinâmica de curto prazo segue um Modelo de Correção de Erro (ECM), no qual δ < 0 mede a velocidade com que desvios do equilíbrio são corrigidos.",
            "Two I(1) series are cointegrated when some β ≠ 0 makes sₜ = yₜ − βxₜ stationary I(0) (Engle & Granger, 1987; Wooldridge, sec. 18.4). In that case, the levels regression is not spurious and short-run dynamics follow an Error Correction Model (ECM), where δ < 0 measures how fast deviations from equilibrium are corrected."
          )),
          shiny::p(tr(
            "No modelo ARCH(1) (Engle, 1982; Wooldridge, seção 12.6), os erros uₜ não têm autocorrelação linear, mas uₜ² depende de uₜ₋₁², produzindo agrupamento de volatilidade. Já na previsão fora da amostra (Wooldridge, seção 18.5; Yuksel e Aydede, cap. 28), o erro de previsão cresce com o horizonte h e é avaliado em observações inéditas via RMSE e MAE.",
            "In the ARCH(1) model (Engle, 1982; Wooldridge, sec. 12.6), errors uₜ have zero linear autocorrelation, yet uₜ² depends on uₜ₋₁², creating volatility clustering. In out-of-sample forecasting (Wooldridge, sec. 18.5; Yuksel & Aydede, ch. 28), forecast uncertainty widens with horizon h and is evaluated on unseen observations via RMSE and MAE."
          )),
          shiny::p(shiny::strong(tr("Experimente: ", "Try it: ")), tr(
            "desmarque \"Séries cointegradas\" para ver o teste de Engle-Granger falhar e δ̂ perder significância; depois alterne para ARCH(1) e para Previsão fora da amostra para comparar RMSE e MAE entre Média, TSLM e TSLM + AR(1).",
            "uncheck \"Cointegrated series\" to watch the Engle-Granger test fail and δ̂ lose significance; then switch to ARCH(1) and Out-of-sample forecast to compare RMSE and MAE across Mean, TSLM, and TSLM + AR(1)."
          ))
        )
      ),
      cartao_cuidados(
        tr("Cuidados", "Watch out"),
        stats::setNames(
          list(
            tr(
              "O teste de Engle-Granger sobre resíduos estimados exige valores críticos mais rigorosos (−3,34 a 5% sem tendência, Wooldridge Tabela 18.4) do que os do teste ADF comum (−2,86).",
              "The Engle-Granger test on estimated residuals requires stricter critical values (−3.34 at 5% without trend, Wooldridge Table 18.4) than standard ADF (−2.86)."
            ),
            tr(
              "Causalidade de Granger mede apenas capacidade preditiva incremental de defasagens de X em prever Y; não estabelece efeito causal estrutural sem desenho de identificação.",
              "Granger causality measures only incremental predictive power of lags of X for Y; it does not establish structural causality without an identification strategy."
            )
          ),
          c(
            tr("Críticos de Engle-Granger", "Engle-Granger criticals"),
            tr("Causalidade de Granger", "Granger causality")
          )
        )
      )
    )
  )
}

mod_alem_series_server <- function(id, modo) {
  shiny::moduleServer(id, function(input, output, session) {
    semente_atual <- shiny::reactiveVal(2046L)
    shiny::observeEvent(input$sortear, {
      semente_atual(semente_atual() + 1L)
    })

    base_z <- shiny::reactive({
      gerar_base_ts(240L, 2L, semente_atual())
    })

    n_deb <- shiny::debounce(shiny::reactive(input$n), 200)

    res_coint <- shiny::reactive({
      shiny::req(input$submodo == "coint", n_deb(), is.finite(input$delta_ecm))
      simular_cointegracao_ecm(
        n = n_deb(),
        cointegrada = isTRUE(input$cointegrada),
        beta = 1.2,
        delta_ecm = input$delta_ecm,
        base_z = base_z()
      )
    })

    res_arch <- shiny::reactive({
      shiny::req(input$submodo == "arch", n_deb(), is.finite(input$alpha1))
      simular_arch1(n = n_deb(), alpha0 = 0.25, alpha1 = input$alpha1, base_z = base_z())
    })

    res_prev <- shiny::reactive({
      shiny::req(input$submodo == "prev", n_deb(), input$h_prev, is.finite(input$rho_prev))
      simular_previsao_oos(
        n_treino = n_deb(),
        h = input$h_prev,
        rho = input$rho_prev,
        base_z = base_z()
      )
    })

    output$tit_vb1 <- shiny::renderText({
      if (input$submodo == "coint") tr("ADF nos resíduos (EG)", "Residual ADF (EG)")
      else if (input$submodo == "arch") tr("α̂₁ estimado (ARCH)", "Estimated α̂₁ (ARCH)")
      else tr("RMSE — Média", "RMSE — Mean")
    })
    output$tit_vb2 <- shiny::renderText({
      if (input$submodo == "coint") tr("Crítico EG (5%)", "EG 5% critical")
      else if (input$submodo == "arch") tr("Teste ARCH(1) (p)", "ARCH(1) test (p)")
      else tr("RMSE — TSLM", "RMSE — TSLM")
    })
    output$tit_vb3 <- shiny::renderText({
      if (input$submodo == "coint") tr("Ajuste ECM (δ̂)", "ECM adjustment (δ̂)")
      else if (input$submodo == "arch") tr("ACF₁(uₜ) vs. ACF₁(uₜ²)", "ACF₁(uₜ) vs. ACF₁(uₜ²)")
      else tr("RMSE — TSLM + AR(1)", "RMSE — TSLM + AR(1)")
    })
    output$tit_vb4 <- shiny::renderText({
      if (input$submodo == "coint") tr("valor-p de δ̂", "p-value of δ̂")
      else if (input$submodo == "arch") tr("Variância média uₜ²", "Mean variance uₜ²")
      else tr("MAE — TSLM + AR(1)", "MAE — TSLM + AR(1)")
    })

    output$vb1 <- shiny::renderText({
      if (input$submodo == "coint") fmt_num(res_coint()$t_eg, 3)
      else if (input$submodo == "arch") fmt_num(res_arch()$alpha1_est, 3)
      else fmt_num(res_prev()$metricas$rmse[1L], 3)
    })
    output$vb2 <- shiny::renderText({
      if (input$submodo == "coint") fmt_num(res_coint()$crit_eg[["5%"]], 2)
      else if (input$submodo == "arch") fmt_p_app(res_arch()$p_alpha1)
      else fmt_num(res_prev()$metricas$rmse[2L], 3)
    })
    output$vb3 <- shiny::renderText({
      if (input$submodo == "coint") fmt_num(res_coint()$delta_ecm_est, 3)
      else if (input$submodo == "arch") {
        d <- res_arch()$df_acf
        paste0(fmt_num(d$acf_u[1L], 2), " / ", fmt_num(d$acf_u2[1L], 2))
      } else {
        fmt_num(res_prev()$metricas$rmse[3L], 3)
      }
    })
    output$vb4 <- shiny::renderText({
      if (input$submodo == "coint") fmt_p_app(res_coint()$delta_ecm_p)
      else if (input$submodo == "arch") fmt_num(mean(res_arch()$df$u2), 3)
      else fmt_num(res_prev()$metricas$mae[3L], 3)
    })

    output$tit_grafico <- shiny::renderText({
      if (input$submodo == "coint") {
        tr("Séries I(1) e resíduo de equilíbrio (ûₜ = yₜ − β̂xₜ)", "I(1) series and equilibrium residual (ûₜ = yₜ − β̂xₜ)")
      } else if (input$submodo == "arch") {
        tr("Agrupamento de volatilidade em uₜ e autocorrelação de uₜ vs. uₜ²", "Volatility clustering in uₜ and autocorrelation of uₜ vs. uₜ²")
      } else {
        tr("Treino, observado fora da amostra e previsão com intervalo de 95%", "Training data, out-of-sample actuals, and forecast with 95% interval")
      }
    })

    output$grafico_alem <- shiny::renderPlot({
      pal <- paleta_modo(modo())
      if (input$submodo == "coint") {
        df <- res_coint()$df
        df_c1 <- data.frame(
          t = rep(df$t, 2L),
          valor = c(df$y, df$x),
          serie = factor(rep(c("Y", "X"), each = nrow(df)), levels = c("Y", "X"))
        )
        p1 <- ggplot2::ggplot(df_c1, ggplot2::aes(x = t, y = valor, colour = serie)) +
          ggplot2::geom_line(linewidth = 0.85) +
          ggplot2::scale_colour_manual(values = stats::setNames(c(pal$destaque, pal$referencia), c("Y", "X"))) +
          ggplot2::labs(title = tr("Trajetórias em nível", "Trajectories in levels"), x = tr("Tempo (t)", "Time (t)"), y = tr("Valor", "Value"), colour = NULL) +
          tema_grafico(modo()) +
          ggplot2::theme(legend.position = "top")

        p2 <- ggplot2::ggplot(df, ggplot2::aes(x = t, y = u_hat)) +
          ggplot2::geom_hline(yintercept = 0, linetype = "dashed", colour = pal$neutro) +
          ggplot2::geom_line(colour = pal$destaque, linewidth = 0.8) +
          ggplot2::labs(title = tr("Resíduo de equilíbrio (estacionário se cointegradas)", "Equilibrium residual (stationary if cointegrated)"), x = tr("Tempo (t)", "Time (t)"), y = expression(hat(u)[t])) +
          tema_grafico(modo())

        grid::grid.newpage()
        grid::pushViewport(grid::viewport(layout = grid::grid.layout(1L, 2L)))
        print(p1, vp = grid::viewport(layout.pos.row = 1L, layout.pos.col = 1L))
        print(p2, vp = grid::viewport(layout.pos.row = 1L, layout.pos.col = 2L))
      } else if (input$submodo == "arch") {
        r <- res_arch()
        p1 <- ggplot2::ggplot(r$df, ggplot2::aes(x = t, y = u)) +
          ggplot2::geom_hline(yintercept = 0, linetype = "dashed", colour = pal$neutro) +
          ggplot2::geom_line(colour = pal$destaque, linewidth = 0.7) +
          ggplot2::labs(title = tr("Série ARCH(1)", "ARCH(1) series"), x = tr("Tempo (t)", "Time (t)"), y = expression(u[t])) +
          tema_grafico(modo())

        df_acf <- data.frame(
          lag = rep(r$df_acf$lag, 2L),
          acf = c(r$df_acf$acf_u, r$df_acf$acf_u2),
          tipo = factor(
            rep(c("u", "u2"), each = nrow(r$df_acf)),
            levels = c("u", "u2"),
            labels = c(tr("ACF de u", "ACF of u"), tr("ACF de u²", "ACF of u²"))
          )
        )
        p2 <- ggplot2::ggplot(df_acf, ggplot2::aes(x = lag, y = acf, fill = tipo)) +
          ggplot2::geom_hline(yintercept = c(-r$df_acf$ic[1L], r$df_acf$ic[1L]), linetype = "dashed", colour = pal$referencia) +
          ggplot2::geom_col(position = "dodge", width = 0.65) +
          ggplot2::scale_fill_manual(values = c(pal$apoio, pal$destaque)) +
          ggplot2::scale_x_continuous(breaks = seq(2L, 12L, by = 2L)) +
          ggplot2::labs(title = tr("Autocorrelação: nível vs. quadrado", "Autocorrelation: level vs. squared"), x = tr("Defasagem (h)", "Lag (h)"), y = "ACF", fill = NULL) +
          tema_grafico(modo()) +
          ggplot2::theme(legend.position = "top")

        grid::grid.newpage()
        grid::pushViewport(grid::viewport(layout = grid::grid.layout(1L, 2L)))
        print(p1, vp = grid::viewport(layout.pos.row = 1L, layout.pos.col = 1L))
        print(p2, vp = grid::viewport(layout.pos.row = 1L, layout.pos.col = 2L))
      } else {
        rp <- res_prev()
        n_tr <- nrow(rp$treino)
        ini_vis <- max(1L, n_tr - 35L)
        df_vis_tr <- rp$treino[ini_vis:n_tr, ]

        lbl_tr <- tr("Treino", "Train")
        lbl_ob <- tr("Observado (teste)", "Observed (test)")
        lbl_ar <- tr("Prev. TSLM + AR(1)", "Forecast TSLM + AR(1)")
        lbl_ts <- tr("Prev. TSLM", "Forecast TSLM")
        df_linhas <- data.frame(
          t = c(df_vis_tr$t, rp$teste$t, rp$teste$t, rp$teste$t),
          valor = c(df_vis_tr$y, rp$teste$y_obs, rp$teste$prev_ar, rp$teste$prev_tslm),
          serie = factor(
            c(
              rep(lbl_tr, nrow(df_vis_tr)),
              rep(lbl_ob, nrow(rp$teste)),
              rep(lbl_ar, nrow(rp$teste)),
              rep(lbl_ts, nrow(rp$teste))
            ),
            levels = c(lbl_tr, lbl_ob, lbl_ar, lbl_ts)
          )
        )

        ggplot2::ggplot() +
          ggplot2::geom_ribbon(data = rp$teste, ggplot2::aes(x = t, ymin = ic_inf, ymax = ic_sup), fill = pal$referencia, alpha = 0.18) +
          ggplot2::geom_line(data = df_linhas, ggplot2::aes(x = t, y = valor, colour = serie, linetype = serie), linewidth = 0.85) +
          ggplot2::scale_colour_manual(values = stats::setNames(
            c(pal$texto, pal$destaque, pal$referencia, pal$apoio),
            c(lbl_tr, lbl_ob, lbl_ar, lbl_ts)
          )) +
          ggplot2::scale_linetype_manual(values = stats::setNames(
            c("solid", "solid", "dashed", "dotted"),
            c(lbl_tr, lbl_ob, lbl_ar, lbl_ts)
          )) +
          ggplot2::labs(
            x = tr("Tempo (t)", "Time (t)"),
            y = expression(y[t]),
            colour = NULL,
            linetype = NULL
          ) +
          tema_grafico(modo()) +
          ggplot2::theme(legend.position = "top")
      }
    }, alt = shiny::reactive({
      if (input$submodo == "coint") {
        tr("Gráficos das séries I(1) em nível e do resíduo de cointegração.", "Plots of I(1) series in levels and the cointegration residual.")
      } else if (input$submodo == "arch") {
        tr("Série ARCH(1) com agrupamento de volatilidade e comparação da ACF de uₜ e uₜ².", "ARCH(1) series with volatility clustering and ACF comparison for uₜ and uₜ².")
      } else {
        tr("Gráfico da janela final de treino, valores observados de teste e previsões com banda de 95%.", "Plot of final training window, test actuals, and forecasts with 95% band.")
      }
    }))
  })
}
