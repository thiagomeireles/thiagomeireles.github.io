# =============================================================================
# Script:  mod_alem_series.R (Aba 4: Para ir além — Cointegração, ARCH e previsão)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-28
#
# Entrada:
#   - _app_scripts/apps/series-temporais/modulos/dados.R
# Saída:
#   - UI e server do menu "Para ir além" (cointegração/DOLS/ECM, ARCH(1) e previsão)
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
            tr("Cointegração, DOLS e ECM", "Cointegration, DOLS & ECM"),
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
        shiny::conditionalPanel(
          condition = "input.cointegrada",
          ns = ns,
          shiny::sliderInput(
            ns("delta_ecm"), tr("Velocidade de ajuste (δ < 0)", "Adjustment speed (δ < 0)"),
            min = -0.80, max = -0.05, value = -0.35, step = 0.05
          )
        )
      ),
      shiny::conditionalPanel(
        condition = "input.submodo == 'arch'",
        ns = ns,
        shiny::sliderInput(
          ns("alpha1"), tr("Persistência da variância (α₁)", "Variance persistence (α₁)"),
          min = 0.0, max = 0.90, value = 0.50, step = 0.05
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
        ns("n"), tr("Tamanho da série / treino (n)", "Series / training length (n)"),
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
    bslib::card(
      bslib::card_header(shiny::textOutput(ns("tit_tabela"))),
      bslib::card_body(shiny::uiOutput(ns("tabela_alem")))
    ),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(
          shiny::p(
            if (identical(idioma, "en")) {
              shiny::tagList(
                "Even when two series are individually I(1), they are cointegrated if a linear combination sₜ = yₜ − βxₜ is stationary ",
                "I(0), reflecting a long-run equilibrium (Engle & Granger, 1987; Wooldridge, 2013, sec. 18.4). While static OLS estimates ",
                "β consistently, valid t inference on β requires the ", shiny::em("leads and lags"), " (DOLS) estimator of Stock and Watson ",
                "(1993, eq. 18.35) with HAC standard errors. Once cointegration is confirmed in Step 1 against Table 18.4 criticals (−3.34 ",
                "at 5%), short-run dynamics follow an Error Correction Model (ECM, eq. 18.38) in which δ < 0 pulls yₜ back toward βxₜ; ",
                "when cointegration is rejected, one omits ûₜ₋₁ and works purely in first differences (eq. 18.36)."
              )
            } else {
              shiny::tagList(
                "Mesmo quando duas séries são individualmente I(1), elas são cointegradas se existir combinação linear sₜ = yₜ − βxₜ ",
                "estacionária I(0), expressando um equilíbrio de longo prazo (Engle e Granger, 1987; Wooldridge, 2013, seção 18.4). ",
                "Embora o MQO estático estime β de forma consistente, testes t válidos sobre β pedem o estimador de avanços e defasagens ",
                "(DOLS / ", shiny::em("leads and lags"), ") de Stock e Watson (1993, eq. 18.35) com erros-padrão HAC. Confirmada a cointegração ",
                "no Passo 1 contra os críticos da Tabela 18.4 (−3,34 a 5%), a dinâmica de curto prazo segue um Modelo de Correção de Erro ",
                "(ECM, eq. 18.38) em que δ < 0 corrige desvios do equilíbrio; quando o Passo 1 não rejeita ausência de cointegração, omite-se ",
                "ûₜ₋₁ e estima-se o modelo apenas em primeiras diferenças (eq. 18.36)."
              )
            }
          ),
          shiny::p(
            if (identical(idioma, "en")) {
              shiny::tagList(
                "In financial and high-frequency series, errors uₜ often exhibit zero linear autocorrelation while their conditional variance ",
                "E(uₜ² | uₜ₋₁) = α₀ + α₁uₜ₋₁² clusters over time—the ARCH(1) process of Engle (1982; Wooldridge, 2013, sec. 12.6, eqs. 12.49–12.50, ",
                "with unconditional variance α₀/(1 − α₁) for α₁ < 1). For out-of-sample forecasting (Wooldridge, 2013, sec. 18.5; Yuksel & Aydede, ",
                "n.d., chs. 28–29), candidate models—recursive AR(1) (eq. 18.55) and direct horizon-specific regressions (Taieb & Hyndman, 2012)—are ",
                "judged on unseen periods against ", shiny::em("benchmarks"), " (historical mean, naive yₙ, and TSLM) via RMSE and MAE (eqs. 18.52–18.53)."
              )
            } else {
              shiny::tagList(
                "Em séries financeiras e de alta frequência, os erros uₜ costumam ter autocorrelação linear nula enquanto sua variância ",
                "condicional E(uₜ² | uₜ₋₁) = α₀ + α₁uₜ₋₁² agrupa períodos turbulentos — o modelo ARCH(1) de Engle (1982; Wooldridge, 2013, ",
                "seção 12.6, eqs. 12.49–12.50, com variância incondicional α₀/(1 − α₁) sob α₁ < 1). Já na previsão fora da amostra ",
                "(Wooldridge, 2013, seção 18.5; Yuksel e Aydede, s.d., caps. 28–29), estratégias recursivas (eq. 18.55) e diretas por ",
                "horizonte (Taieb e Hyndman, 2012) são comparadas em períodos não vistos contra ", shiny::em("benchmarks"),
                " simples (média histórica, último valor yₙ e TSLM) via RMSE e MAE (eqs. 18.52–18.53)."
              )
            }
          ),
          shiny::p(
            shiny::strong(tr("Experimente: ", "Try it: ")),
            tr(
              "desmarque \"Séries cointegradas\" para ver a estatística de Engle-Granger ficar acima de −3,34 (o Passo 1 não rejeita ausência de cointegração, e nem o DOLS nem o Passo 2 têm leitura usual); depois mude para ARCH(1) e eleve α₁ até 0,85: a ACF de uₜ pode passar da banda tracejada, que supõe ruído i.i.d., mas fica dentro da banda robusta pontilhada, enquanto a de uₜ² ganha picos e o α̂₁ por MQO fica bem abaixo do valor verdadeiro. Por fim, passe à Previsão e compare a coluna MAE (s ≤ 4), onde o AR(1) recursivo e o direto costumam ganhar do TSLM, com o RMSE do horizonte inteiro, onde a vantagem se dilui.",
              "uncheck \"Cointegrated series\" to watch the Engle-Granger statistic stay above −3.34 (Step 1 fails to reject no cointegration, so neither DOLS nor Step 2 has its usual reading); next switch to ARCH(1) and raise α₁ to 0.85: the ACF of uₜ may cross the dashed band, which assumes i.i.d. noise, but stays inside the dotted robust band, while the ACF of uₜ² spikes and the OLS α̂₁ falls well below the true value. Finally, open the forecast and compare the MAE (s ≤ 4) column, where recursive and direct AR(1) usually beat TSLM, with the full-horizon RMSE, where the advantage fades."
            )
          )
        )
      ),
      cartao_cuidados(
        tr("Cuidados", "Watch out"),
        stats::setNames(
          list(
            tr(
              "Como o MQO minimiza a variância residual em yₜ ~ xₜ, os resíduos aparentam ser mais estacionários do que a série verdadeira; use os críticos de Engle-Granger (−3,34 a 5% sem tendência, Tabela 18.4) no Passo 1 e só interprete o teste t de δ̂ no ECM quando a cointegração for confirmada (sem cointegração, ûₜ₋₁ segue I(1) e distorce o valor-p convencional de δ̂).",
              "Because OLS minimizes residual variance in yₜ ~ xₜ, estimated residuals look more stationary than the true error; use Engle-Granger criticals (−3.34 at 5% without trend, Table 18.4) in Step 1 and only rely on the t test of δ̂ in the ECM once cointegration is confirmed (without cointegration, ûₜ₋₁ stays I(1) and distorts the conventional p-value of δ̂)."
            ),
            tr(
              "Teste e trate sempre a correlação serial antes de aplicar testes de heterocedasticidade como Breusch-Pagan ou White, uma vez que autocorrelação em uₜ invalida essas estatísticas (Wooldridge, 2013, seção 12.6).",
              "Always test and address serial correlation before running heteroskedasticity tests such as Breusch-Pagan or White, since autocorrelation in uₜ invalidates those statistics (Wooldridge, 2013, sec. 12.6)."
            ),
            tr(
              "A regressão de uₜ² em uₜ₋₁² (eq. 12.50) serve para testar ARCH, mas estima mal α₁: em amostras moderadas o α̂₁ por MQO fica abaixo do verdadeiro, e máxima verossimilhança ou MQP são mais eficientes (Wooldridge, 2013, seção 12.6). Com α₁ ≥ 1/√3 ≈ 0,58, uₜ⁴ deixa de ter esperança finita (Engle, 1982), uₜ² passa a ter caudas pesadas e a média amostral de uₜ² demora a chegar em α₀/(1 − α₁). A banda ±1,96/√n e o Ljung-Box de uₜ supõem ausência de ARCH e rejeitam demais sob ele; a banda robusta usa Var(ρ̂ₕ) ≈ Σuₜ²uₜ₋ₕ²/(Σuₜ²)².",
              "Regressing uₜ² on uₜ₋₁² (eq. 12.50) works as a test for ARCH but estimates α₁ poorly: in moderate samples the OLS α̂₁ falls below the true value, and maximum likelihood or WLS are more efficient (Wooldridge, 2013, sec. 12.6). With α₁ ≥ 1/√3 ≈ 0.58, uₜ⁴ no longer has a finite expectation (Engle, 1982), uₜ² becomes heavy-tailed and the sample mean of uₜ² is slow to reach α₀/(1 − α₁). The ±1.96/√n band and the Ljung-Box test on uₜ assume no ARCH and over-reject under it; the robust band uses Var(ρ̂ₕ) ≈ Σuₜ²uₜ₋ₕ²/(Σuₜ²)²."
            ),
            tr(
              "Causalidade de Granger (Granger, 1969; Wooldridge, 2013, eq. 18.51) avalia apenas se defasagens de X reduzem o erro de previsão de Y além do próprio passado de Y, ainda que não seja possível estabelecer efeito causal estrutural sem desenho de identificação.",
              "Granger causality (Granger, 1969; Wooldridge, 2013, eq. 18.51) tests only whether lags of X improve forecasts of Y beyond Y's own past, although structural causal effects cannot be established without an identification design."
            )
          ),
          c(
            tr("Passo 1 antes do ECM", "Step 1 before ECM"),
            tr("Ordem dos diagnósticos", "Diagnostic order"),
            tr("Estimar α₁ por MQO", "Estimating α₁ by OLS"),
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
      gerar_base_ts(280L, 2L, semente_atual())
    })

    n_deb <- shiny::debounce(shiny::reactive(input$n), 180)
    delta_deb <- shiny::debounce(shiny::reactive(input$delta_ecm), 180)
    alpha1_deb <- shiny::debounce(shiny::reactive(input$alpha1), 180)
    rho_prev_deb <- shiny::debounce(shiny::reactive(input$rho_prev), 180)

    res_coint <- shiny::reactive({
      shiny::req(input$submodo == "coint", n_deb(), is.finite(delta_deb()))
      simular_cointegracao_ecm(
        n = n_deb(),
        cointegrada = isTRUE(input$cointegrada),
        beta = 1.2,
        delta_ecm = delta_deb(),
        base_z = base_z()
      )
    })

    res_arch <- shiny::reactive({
      shiny::req(input$submodo == "arch", n_deb(), is.finite(alpha1_deb()))
      simular_arch1(n = n_deb(), alpha0 = 0.25, alpha1 = alpha1_deb(), base_z = base_z())
    })

    res_prev <- shiny::reactive({
      shiny::req(input$submodo == "prev", n_deb(), input$h_prev, is.finite(rho_prev_deb()))
      simular_previsao_oos(
        n_treino = n_deb(),
        h = input$h_prev,
        rho = rho_prev_deb(),
        base_z = base_z()
      )
    })

    output$tit_vb1 <- shiny::renderText({
      if (input$submodo == "coint") tr("ADF nos resíduos (EG)", "Residual ADF (EG)")
      else if (input$submodo == "arch") tr("α̂₁ por MQO (EP)", "OLS α̂₁ (SE)")
      else tr("RMSE — Média (MEAN)", "RMSE — Mean (MEAN)")
    })
    output$tit_vb2 <- shiny::renderText({
      if (input$submodo == "coint") tr("Decisão EG 5% (crít. −3,34)", "EG 5% decision (crit. −3.34)")
      else if (input$submodo == "arch") tr("Teste LM de Engle (p)", "Engle LM test (p)")
      else tr("RMSE — TSLM", "RMSE — TSLM")
    })
    output$tit_vb3 <- shiny::renderText({
      if (input$submodo == "coint") tr("β̂ longo prazo (DOLS)", "Long-run β̂ (DOLS)")
      else if (input$submodo == "arch") tr("ACF₁(uₜ) vs. ACF₁(uₜ²)", "ACF₁(uₜ) vs. ACF₁(uₜ²)")
      else tr("RMSE — TSLM + AR(1) rec.", "RMSE — Rec. TSLM + AR(1)")
    })
    output$tit_vb4 <- shiny::renderText({
      if (input$submodo == "coint") tr("Ajuste ECM δ̂ (EP)", "ECM adjustment δ̂ (SE)")
      else if (input$submodo == "arch") tr("Média uₜ² vs. α₀/(1−α₁)", "Mean uₜ² vs. α₀/(1−α₁)")
      else tr("RMSE — TSLM + AR(1) dir.", "RMSE — Dir. TSLM + AR(1)")
    })

    output$vb1 <- shiny::renderText({
      if (input$submodo == "coint") fmt_num(res_coint()$t_eg, 3)
      else if (input$submodo == "arch") {
        r <- res_arch()
        paste0(fmt_num(r$alpha1_est, 3), " (", fmt_num(r$ep_alpha1, 2), ")")
      } else {
        fmt_num(res_prev()$metricas$rmse[1L], 3)
      }
    })
    output$vb2 <- shiny::renderText({
      if (input$submodo == "coint") {
        if (res_coint()$rejeita_eg) tr("Cointegradas", "Cointegrated")
        else tr("Sem cointegração", "Not cointegrated")
      } else if (input$submodo == "arch") {
        fmt_p_app(res_arch()$p_lm_arch)
      } else {
        fmt_num(res_prev()$metricas$rmse[3L], 3)
      }
    })
    output$vb3 <- shiny::renderText({
      if (input$submodo == "coint") {
        r <- res_coint()
        paste0(fmt_num(r$beta_dols, 3), " (", fmt_num(r$ep_dols_hac, 2), ")")
      } else if (input$submodo == "arch") {
        d <- res_arch()$df_acf
        paste0(fmt_num(d$acf_u[1L], 2), " / ", fmt_num(d$acf_u2[1L], 2))
      } else {
        fmt_num(res_prev()$metricas$rmse[4L], 3)
      }
    })
    output$vb4 <- shiny::renderText({
      if (input$submodo == "coint") {
        r <- res_coint()
        paste0(fmt_num(r$delta_ecm_est, 3), " (", fmt_num(r$delta_ecm_ep, 2), ")")
      } else if (input$submodo == "arch") {
        r <- res_arch()
        paste0(fmt_num(r$var_amostral, 2), " / ", fmt_num(r$var_teorica, 2))
      } else {
        fmt_num(res_prev()$metricas$rmse[5L], 3)
      }
    })

    output$tit_grafico <- shiny::renderText({
      if (input$submodo == "coint") {
        tr("Séries I(1) em nível e resíduo de equilíbrio (ûₜ = yₜ − α̂ − β̂xₜ)", "I(1) series in levels and equilibrium residual (ûₜ = yₜ − α̂ − β̂xₜ)")
      } else if (input$submodo == "arch") {
        tr("Agrupamento de volatilidade em uₜ e correlograma de uₜ vs. uₜ²", "Volatility clustering in uₜ and correlogram of uₜ vs. uₜ²")
      } else {
        tr("Janela final de treino, realizado no teste e previsões com intervalo de 95%", "Final training window, test actuals, and forecasts with 95% interval")
      }
    })

    output$tit_tabela <- shiny::renderText({
      if (input$submodo == "coint") {
        tr("Estimação de longo prazo (Engle-Granger vs. DOLS) e dinâmica de curto prazo (ECM vs. Δ)", "Long-run estimation (Engle-Granger vs. DOLS) and short-run dynamics (ECM vs. Δ)")
      } else if (input$submodo == "arch") {
        tr("Diagnóstico de dependência linear vs. variância condicional ARCH(1)", "Linear dependence vs. ARCH(1) conditional variance diagnostics")
      } else {
        tr("Avaliação de acurácia fora da amostra nos h períodos de teste (RMSE e MAE)", "Out-of-sample forecast accuracy over the h test periods (RMSE and MAE)")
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
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          ggplot2::labs(
            title = tr("Trajetórias I(1) em nível", "I(1) trajectories in levels"),
            x = tr("Tempo (t)", "Time (t)"),
            y = tr("Valor", "Value"),
            colour = NULL
          ) +
          tema_grafico(modo()) +
          ggplot2::theme(legend.position = "top")

        p2 <- ggplot2::ggplot(df, ggplot2::aes(x = t, y = u_hat)) +
          ggplot2::geom_hline(yintercept = 0, linetype = "dashed", colour = pal$neutro) +
          ggplot2::geom_line(colour = pal$destaque, linewidth = 0.8) +
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          ggplot2::labs(
            title = if (res_coint()$rejeita_eg) {
              tr("Resíduo de equilíbrio: I(0)", "Equilibrium residual: I(0)")
            } else {
              tr("Resíduo espúrio: permanece I(1)", "Spurious residual: remains I(1)")
            },
            x = tr("Tempo (t)", "Time (t)"),
            y = expression(hat(u)[t])
          ) +
          tema_grafico(modo())

        desenhar_paineis_grid(p1, p2, pal)
      } else if (input$submodo == "arch") {
        r <- res_arch()
        p1 <- ggplot2::ggplot(r$df, ggplot2::aes(x = t, y = u)) +
          ggplot2::geom_hline(yintercept = 0, linetype = "dashed", colour = pal$neutro) +
          ggplot2::geom_line(colour = pal$destaque, linewidth = 0.72) +
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          ggplot2::labs(
            title = tr("Série ARCH(1)", "ARCH(1) series"),
            x = tr("Tempo (t)", "Time (t)"),
            y = expression(u[t])
          ) +
          tema_grafico(modo())

        df_acf <- data.frame(
          lag = rep(r$df_acf$lag, 2L),
          acf = c(r$df_acf$acf_u, r$df_acf$acf_u2),
          tipo = factor(
            rep(c("u", "u2"), each = nrow(r$df_acf)),
            levels = c("u", "u2"),
            labels = c(tr("Nível (u)", "Level (u)"), tr("Quadrado (u²)", "Squared (u²)"))
          )
        )
        # Repete o último degrau para a banda cobrir também a barra do último lag
        ic_rob <- c(r$df_acf$ic_rob, utils::tail(r$df_acf$ic_rob, 1L))
        df_rob <- data.frame(lag = c(r$df_acf$lag, max(r$df_acf$lag) + 1L), sup = ic_rob, inf = -ic_rob)
        p2 <- ggplot2::ggplot(df_acf, ggplot2::aes(x = lag, y = acf, fill = tipo)) +
          ggplot2::geom_hline(yintercept = c(-r$df_acf$ic[1L], r$df_acf$ic[1L]), linetype = "dashed", colour = pal$referencia) +
          ggplot2::geom_hline(yintercept = 0, colour = pal$neutro) +
          ggplot2::geom_col(position = "dodge", width = 0.65) +
          ggplot2::geom_step(data = df_rob, ggplot2::aes(x = lag - 0.5, y = sup), inherit.aes = FALSE,
                             direction = "hv", colour = pal$texto, linetype = "dotted", linewidth = 0.8) +
          ggplot2::geom_step(data = df_rob, ggplot2::aes(x = lag - 0.5, y = inf), inherit.aes = FALSE,
                             direction = "hv", colour = pal$texto, linetype = "dotted", linewidth = 0.8) +
          ggplot2::scale_fill_manual(values = c(pal$apoio, pal$destaque)) +
          ggplot2::scale_x_continuous(breaks = seq(2L, 12L, by = 2L)) +
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          ggplot2::labs(
            title = tr("ACF: nível vs. quadrado", "ACF: level vs. squared"),
            subtitle = tr("Tracejada: banda i.i.d. | Pontilhada: robusta", "Dashed: i.i.d. band | Dotted: robust"),
            x = tr("Defasagem (h)", "Lag (h)"),
            y = "ACF",
            fill = NULL
          ) +
          tema_grafico(modo()) +
          ggplot2::theme(legend.position = "top")

        desenhar_paineis_grid(p1, p2, pal)
      } else {
        rp <- res_prev()
        n_tr <- nrow(rp$treino)
        ini_vis <- max(1L, n_tr - 35L)
        df_vis_tr <- rp$treino[ini_vis:n_tr, ]
        ult_t <- df_vis_tr$t[nrow(df_vis_tr)]
        ult_y <- df_vis_tr$y[nrow(df_vis_tr)]

        lbl_tr <- tr("Treino", "Train")
        lbl_ob <- tr("Realizado (teste)", "Actual (test)")
        lbl_ar <- tr("TSLM + AR(1) rec.", "Rec. TSLM + AR(1)")
        lbl_ts <- tr("TSLM", "TSLM")

        # Conecta visualmente o último ponto observado de treino ao primeiro passo de teste
        df_linhas <- data.frame(
          t = c(df_vis_tr$t, c(ult_t, rp$teste$t), c(ult_t, rp$teste$t), c(ult_t, rp$teste$t)),
          valor = c(df_vis_tr$y, c(ult_y, rp$teste$y_obs), c(ult_y, rp$teste$prev_ar), c(ult_y, rp$teste$prev_tslm)),
          serie = factor(
            c(
              rep(lbl_tr, nrow(df_vis_tr)),
              rep(lbl_ob, nrow(rp$teste) + 1L),
              rep(lbl_ar, nrow(rp$teste) + 1L),
              rep(lbl_ts, nrow(rp$teste) + 1L)
            ),
            levels = c(lbl_tr, lbl_ob, lbl_ar, lbl_ts)
          )
        )

        ggplot2::ggplot() +
          ggplot2::geom_ribbon(
            data = rp$teste,
            ggplot2::aes(x = t, ymin = ic_inf, ymax = ic_sup),
            fill = pal$referencia, alpha = 0.18
          ) +
          ggplot2::geom_vline(xintercept = n_tr + 0.5, linetype = "dotted", colour = pal$neutro, linewidth = 0.8) +
          ggplot2::geom_line(
            data = df_linhas,
            ggplot2::aes(x = t, y = valor, colour = serie, linetype = serie, linewidth = serie)
          ) +
          # TSLM mais grosso e em traço longo: o pontilhado fino sumia sob o AR(1), sobretudo no modo escuro
          ggplot2::scale_linewidth_manual(values = stats::setNames(
            c(0.88, 0.95, 0.95, 1.25),
            c(lbl_tr, lbl_ob, lbl_ar, lbl_ts)
          )) +
          ggplot2::scale_colour_manual(values = stats::setNames(
            c(pal$texto, pal$destaque, pal$referencia, pal$apoio),
            c(lbl_tr, lbl_ob, lbl_ar, lbl_ts)
          )) +
          ggplot2::scale_linetype_manual(values = stats::setNames(
            c("solid", "solid", "dashed", "longdash"),
            c(lbl_tr, lbl_ob, lbl_ar, lbl_ts)
          )) +
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          ggplot2::labs(
            subtitle = sprintf(
              tr("Corte treino/teste em t = %d | Faixa: intervalo de previsão aproximado de 95%% (TSLM + AR(1))", "Train/test split at t = %d | Band: approximate 95%% forecast interval (TSLM + AR(1))"),
              n_tr
            ),
            x = tr("Tempo (t)", "Time (t)"),
            y = expression(y[t]),
            colour = NULL,
            linetype = NULL,
            linewidth = NULL
          ) +
          tema_grafico(modo()) +
          ggplot2::theme(legend.position = "top")
      }
    }, bg = "transparent", alt = shiny::reactive({
      if (input$submodo == "coint") {
        tr("Gráficos das séries I(1) em nível e do resíduo de cointegração.", "Plots of I(1) series in levels and the cointegration residual.")
      } else if (input$submodo == "arch") {
        tr("Série ARCH(1) com agrupamento de volatilidade e comparação da ACF de uₜ e uₜ².", "ARCH(1) series with volatility clustering and ACF comparison for uₜ and uₜ².")
      } else {
        tr("Gráfico da janela final de treino, valores observados de teste e previsões com banda de 95%.", "Plot of final training window, test actuals, and forecasts with 95% band.")
      }
    }))

    output$tabela_alem <- shiny::renderUI({
      if (input$submodo == "coint") {
        r <- res_coint()
        nota_ecm <- if (r$rejeita_eg) {
          tr("Válido (Passo 1 confirma cointegração)", "Valid (Step 1 confirms cointegration)")
        } else {
          tr("Não usar (Passo 1 não rejeita I(1) nos resíduos)", "Do not use (Step 1 fails to reject I(1) residuals)")
        }
        # Sem cointegração não há β de longo prazo a estimar: o DOLS também vira regressão espúria
        nota_dols <- if (r$rejeita_eg) {
          sprintf(tr("Inferência assintótica válida sobre β (p = %s)", "Valid asymptotic inference on β (p = %s)"), fmt_p_app(r$p_dols_hac))
        } else {
          tr("Sem cointegração, β não existe e o valor-p não vale", "Without cointegration there is no β and the p-value is meaningless")
        }
        df_show <- data.frame(
          etapa = c(
            tr("1. MQO estático em nível (Engle-Granger, eq. 18.31)", "1. Static OLS in levels (Engle-Granger, eq. 18.31)"),
            tr("2. DOLS leads & lags + HAC (Stock-Watson, eq. 18.35)", "2. DOLS leads & lags + HAC (Stock-Watson, eq. 18.35)"),
            tr("3. ECM curto prazo: ajuste δ̂ em ûₜ₋₁ (eq. 18.38)", "3. Short-run ECM: speed δ̂ on ûₜ₋₁ (eq. 18.38)"),
            tr("4. Modelo em diferenças sem ûₜ₋₁: γ̂₀ em Δxₜ (eq. 18.36)", "4. Pure first differences without ûₜ₋₁: γ̂₀ on Δxₜ (eq. 18.36)")
          ),
          est = fmt_num(c(r$beta_eg, r$beta_dols, r$delta_ecm_est, r$gamma_dx_fd), 4),
          ep = fmt_num(c(r$ep_eg_ingenuo, r$ep_dols_hac, r$delta_ecm_ep, r$ep_dx_fd), 4),
          leitura = c(
            tr("EP convencional inválido sem exog. estrita", "Conventional SE invalid without strict exog."),
            nota_dols,
            nota_ecm,
            tr("Especificação indicada quando não há cointegração", "Recommended specification when not cointegrated")
          )
        )
        names(df_show) <- c(
          tr("Equação / parâmetro", "Equation / parameter"),
          tr("Estimativa", "Estimate"),
          tr("EP", "SE"),
          tr("Diagnóstico metodológico", "Methodological diagnostic")
        )
        tabela_html(df_show, classes = c("", "num", "num", "leitura"))
      } else if (input$submodo == "arch") {
        r <- res_arch()
        lb_u <- stats::Box.test(r$df$u, lag = 6L, type = "Ljung-Box")
        lb_u2 <- stats::Box.test(r$df$u2, lag = 6L, type = "Ljung-Box")
        df_show <- data.frame(
          diag = c(
            tr("Autocorrelação linear em nível uₜ (Ljung-Box, q = 6)", "Linear autocorrelation in level uₜ (Ljung-Box, q = 6)"),
            tr("Autocorrelação nos quadrados uₜ² (Ljung-Box, q = 6)", "Squared-error autocorrelation uₜ² (Ljung-Box, q = 6)"),
            tr("Regressão ARCH(1): uₜ² ~ uₜ₋₁² (eq. 12.50, teste t)", "ARCH(1) regression: uₜ² ~ uₜ₋₁² (eq. 12.50, t test)"),
            tr("Teste LM de Engle: (n − 1)·R² ~ χ²₁", "Engle LM test: (n − 1)·R² ~ χ²₁")
          ),
          estat = fmt_num(c(as.numeric(lb_u$statistic), as.numeric(lb_u2$statistic), r$t_alpha1, r$lm_arch), 3),
          pval = fmt_p_app(c(lb_u$p.value, lb_u2$p.value, r$p_alpha1, r$p_lm_arch))
        )
        names(df_show) <- c(
          tr("Diagnóstico", "Diagnostic"),
          tr("Estatística", "Statistic"),
          tr("valor-p", "p-value")
        )
        tabela_html(df_show, classes = c("", "num", "num"))
      } else {
        rp <- res_prev()
        m <- rp$metricas
        idx_min <- which.min(m$rmse)
        nomes_mod <- c(
          tr("1. Média histórica (MEAN)", "1. Historical mean (MEAN)"),
          tr("2. Ingênuo / último valor observado (yₙ)", "2. Naive / last observed value (yₙ)"),
          tr("3. Tendência + sazonalidade (TSLM)", "3. Trend + seasonality (TSLM)"),
          tr("4. TSLM + AR(1) recursivo (eq. 18.55)", "4. Recursive TSLM + AR(1) (eq. 18.55)"),
          tr("5. TSLM + AR(1) direto (1 modelo por passo s)", "5. Direct TSLM + AR(1) (1 model per horizon s)")
        )
        notas <- ifelse(
          seq_len(nrow(m)) == idx_min,
          tr("Menor RMSE fora da amostra", "Lowest out-of-sample RMSE"),
          "—"
        )
        df_show <- data.frame(
          modelo = nomes_mod,
          rmse = fmt_num(m$rmse, 4),
          mae = fmt_num(m$mae, 4),
          mae_curto = fmt_num(m$mae_curto, 4),
          nota = notas
        )
        names(df_show) <- c(
          tr("Estratégia de previsão", "Forecasting strategy"),
          "RMSE",
          "MAE",
          sprintf("MAE (s ≤ %d)", rp$h_curto),
          tr("Destaque", "Note")
        )
        tabela_html(df_show, classes = c("", "num", "num", "num", "leitura"))
      }
    })
  })
}
