# =============================================================================
# Script:  mod_correlacao_serial.R (Aba 3: Correlação serial, testes e HAC)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-28
#
# Entrada:
#   - _app_scripts/apps/series-temporais/modulos/dados.R
# Saída:
#   - UI e server do módulo de correlação serial, testes e correções (FGLS/HAC)
# =============================================================================

mod_correlacao_serial_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 310,
      shiny::selectInput(
        ns("regime_exog"),
        tr("Regime de exogeneidade", "Exogeneity regime"),
        choices = stats::setNames(
          c("estrita", "feedback", "ylag_ar1"),
          c(
            tr("Exogeneidade estrita + erro AR(1) (TS.3)", "Strict exogeneity + AR(1) error (TS.3)"),
            tr("Retroalimentação futura em Xₜ₊₁ (eq. 12.35)", "Future feedback into Xₜ₊₁ (eq. 12.35)"),
            tr("Modelo dinâmico com yₜ₋₁ + erro AR(1) (eq. 12.9)", "Dynamic yₜ₋₁ + AR(1) error (eq. 12.9)")
          )
        ),
        selected = "estrita"
      ),
      shiny::sliderInput(
        ns("rho_u"), tr("Parâmetro de correlação do erro (ρ)", "Error correlation parameter (ρ)"),
        min = -0.85, max = 0.90, value = 0.70, step = 0.05
      ),
      shiny::sliderInput(
        ns("rho_x"), tr("Persistência exógena de Xₜ (ρ_x)", "Exogenous persistence of Xₜ (ρ_x)"),
        min = 0.0, max = 0.90, value = 0.80, step = 0.05
      ),
      shiny::sliderInput(
        ns("g_nw"), tr("Truncamento Newey-West (g)", "Newey-West truncation lag (g)"),
        min = 0L, max = 10L, value = 4L, step = 1L
      ),
      shiny::sliderInput(
        ns("q_bg"), tr("Ordem Breusch-Godfrey / Ljung-Box (q)", "Breusch-Godfrey / Ljung-Box order (q)"),
        min = 1L, max = 6L, value = 3L, step = 1L
      ),
      shiny::sliderInput(
        ns("n"), tr("Tamanho da série (n)", "Series length (n)"),
        min = 50L, max = 200L, value = 100L, step = 10L
      ),
      shiny::actionButton(ns("sortear"), tr("Nova amostra", "New sample"), class = "btn-outline-primary w-100")
    ),
    bslib::layout_columns(
      col_widths = c(3, 3, 3, 3),
      bslib::value_box(
        title = "Durbin-Watson (DW)",
        value = shiny::textOutput(ns("vb_dw")),
        theme = "info"
      ),
      bslib::value_box(
        title = tr("Durbin AR(1) geral (p)", "General Durbin AR(1) (p)"),
        value = shiny::textOutput(ns("vb_ar1")),
        theme = "primary"
      ),
      bslib::value_box(
        title = tr("Breusch-Godfrey LM (p)", "Breusch-Godfrey LM (p)"),
        value = shiny::textOutput(ns("vb_bg")),
        theme = "info"
      ),
      bslib::value_box(
        title = tr("Ljung-Box Q (p)", "Ljung-Box Q (p)"),
        value = shiny::textOutput(ns("vb_lb")),
        theme = "primary"
      )
    ),
    bslib::card(
      bslib::card_header(tr("Resíduos MQO ûₜ no tempo e dispersão ûₜ × ûₜ₋₁", "OLS residuals ûₜ over time and ûₜ × ûₜ₋₁ scatter")),
      bslib::card_body(shiny::plotOutput(ns("grafico_residuos"), height = "340px"))
    ),
    bslib::card(
      bslib::card_header(shiny::textOutput(ns("tit_tabela"))),
      bslib::card_body(shiny::uiOutput(ns("tabela_metodos")))
    ),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(
          shiny::p(
            if (identical(idioma, "en")) {
              shiny::tagList(
                "How serial correlation affects estimation depends on the exogeneity structure of the regressors. ",
                "Under contemporaneous exogeneity E(uₜ | xₜ) = 0 and weak dependence (TS.1'–TS.3'), OLS remains consistent, ",
                "yet positive correlation in both uₜ and xₜ causes conventional standard errors to underestimate Var(β̂₁) ",
                "(Wooldridge, 2013, sec. 12.1, eq. 12.4). Newey and West (1987) correct OLS inference via HAC standard errors ",
                "with Bartlett weights 1 − h/(g + 1) (eqs. 12.42–12.43) without requiring strict exogeneity. Feasible GLS—Cochrane and ",
                "Orcutt (1949), which drops t = 1, and Prais and Winsten (1954), which retains t = 1 weighted by √(1 − ρ̂²) (eq. 12.31)—gains ",
                "asymptotic efficiency when TS.3 holds, but requires Cov(xₜ₋₁ + xₜ₊₁, uₜ) = 0 (eq. 12.35): if xₜ₊₁ reacts to past shocks (",
                shiny::em("feedback"), "), quasi-differencing mixes xₜ₊₁ with uₜ and makes FGLS inconsistent while OLS + HAC stays valid."
              )
            } else {
              shiny::tagList(
                "O impacto da correlação serial sobre a estimação depende do regime de exogeneidade dos regressores. ",
                "Sob exogeneidade contemporânea E(uₜ | xₜ) = 0 e dependência fraca (TS.1'–TS.3'), o MQO permanece consistente, ",
                "mas a persistência simultânea de uₜ e xₜ faz a fórmula usual subestimar Var(β̂₁) (Wooldridge, 2013, seção 12.1, eq. 12.4). ",
                "Newey e West (1987) corrigem a inferência do próprio MQO com erros-padrão HAC e pesos de Bartlett 1 − h/(g + 1) ",
                "(eqs. 12.42–12.43), dispensando exogeneidade estrita. Por outro lado, o FGLS — Cochrane e Orcutt (1949), que descarta t = 1, ",
                "e Prais e Winsten (1954), que preserva t = 1 ponderado por √(1 − ρ̂²) (eq. 12.31) — ganha eficiência assintótica sob TS.3, ",
                "mas exige Cov(xₜ₋₁ + xₜ₊₁, uₜ) = 0 (eq. 12.35): quando xₜ₊₁ reage a choques passados (", shiny::em("feedback"),
                "), a quase-diferenciação mistura xₜ₊₁ com uₜ e torna o FGLS inconsistente, enquanto MQO + HAC segue válido."
              )
            }
          ),
          shiny::p(
            if (identical(idioma, "en")) {
              shiny::tagList(
                "A distinct failure arises when a lagged dependent variable yₜ₋₁ coexists with an AR(1) error uₜ = ρuₜ₋₁ + eₜ ",
                "(Wooldridge, 2013, sec. 12.1, eqs. 12.8–12.9): because Cov(yₜ₋₁, uₜ) = ρCov(yₜ₋₁, uₜ₋₁) ≠ 0, even TS.3' fails and ",
                "OLS itself becomes inconsistent due to incomplete dynamics. Substituting uₜ₋₁ reveals that the dynamically complete ",
                "specification includes yₜ₋₂ and xₜ₋₁ (ARDL, eq. 12.9), recovering β₁ = 1.50 and serially uncorrelated innovations."
              )
            } else {
              shiny::tagList(
                "Uma falha distinta ocorre quando a variável dependente defasada yₜ₋₁ coexiste com erro AR(1) uₜ = ρuₜ₋₁ + eₜ ",
                "(Wooldridge, 2013, seção 12.1, eqs. 12.8–12.9): uma vez que Cov(yₜ₋₁, uₜ) = ρCov(yₜ₋₁, uₜ₋₁) ≠ 0, até TS.3' falha e ",
                "o próprio MQO torna-se inconsistente por dinâmica incompleta. Ao substituir uₜ₋₁, verifica-se que o modelo dinamicamente ",
                "completo inclui yₜ₋₂ e xₜ₋₁ (ARDL, eq. 12.9), recuperando β₁ = 1,50 com inovações sem autocorrelação."
              )
            }
          ),
          shiny::p(
            shiny::strong(tr("Experimente: ", "Try it: ")),
            tr(
              "sob \"Exogeneidade estrita\" com ρ = 0,80, compare o EP subestimado do MQO convencional com o do Newey-West e a eficiência do Prais-Winsten; mude para \"Retroalimentação futura\" para ver MQO permanecer perto de 1,50 enquanto Prais-Winsten e Cochrane-Orcutt desviam para cima (com ρ negativo, desviam para baixo; com ρ = 0, não há retroalimentação e todos ficam perto de 1,50); por fim, escolha \"Modelo dinâmico com yₜ₋₁\" para ver o MQO curto enviesar β̂₁ e a linha \"ARDL completo (eq. 12.9)\" corrigir o viés.",
              "under \"Strict exogeneity\" with ρ = 0.80, compare the understated conventional OLS SE against Newey-West and efficient Prais-Winsten; switch to \"Future feedback\" to see OLS stay near 1.50 while Prais-Winsten and Cochrane-Orcutt drift upward (with negative ρ they drift downward; with ρ = 0 there is no feedback and all stay near 1.50); finally, pick \"Dynamic yₜ₋₁\" to watch short OLS bias β̂₁ while the \"Full ARDL (eq. 12.9)\" row removes the bias."
            )
          )
        )
      ),
      cartao_cuidados(
        tr("Cuidados", "Watch out"),
        stats::setNames(
          list(
            tr(
              "O teste de Durbin e Watson (1950, 1951) possui faixa inconclusiva [d_L, d_U] e é inválido com regressores não estritamente exógenos; nesses casos, use a regressão auxiliar com todos os regressores de Durbin (1970, eq. 12.18) e Breusch (1978) e Godfrey (1978, eq. 12.24), reservando Ljung e Box (1978) sobretudo a séries univariadas/ARIMA (Yuksel e Aydede, s.d., seção 28.6).",
              "The Durbin and Watson (1950, 1951) statistic has an inconclusive region [d_L, d_U] and is invalid without strict exogeneity; use the auxiliary regression including all covariates from Durbin (1970, eq. 12.18) and Breusch (1978) and Godfrey (1978, eq. 12.24), reserving Ljung and Box (1978) mainly for univariate/ARIMA residuals (Yuksel & Aydede, n.d., sec. 28.6)."
            ),
            tr(
              "Não compare o R² do Prais-Winsten ou Cochrane-Orcutt (calculado em dados quase-diferenciados) com o R² em níveis; além disso, a primeira diferença (Δ, eq. 12.38) é indicada quando ρ se aproxima de 1, pois com ρ ≈ 0 ela induz autocorrelação MA(1) negativa nos erros diferenciados.",
              "Do not compare R² from Prais-Winsten or Cochrane-Orcutt (computed on quasi-differenced data) with levels R²; moreover, first differencing (Δ, eq. 12.38) suits ρ near 1, whereas under ρ ≈ 0 it induces negative MA(1) autocorrelation in differenced errors."
            ),
            tr(
              "Em dados em painel e Diferenças em Diferenças com múltiplos períodos, a correlação serial dentro de cada unidade exige clusterizar os erros-padrão no nível transversal — por exemplo, estado — e nunca em estado × ano (Bertrand et al., 2004; Angrist e Pischke, 2009, seção 8.2.2).",
              "In panel data and multi-period Difference-in-Differences, within-unit serial correlation requires clustering standard errors at the cross-sectional unit level—such as state—never at state × year (Bertrand et al., 2004; Angrist & Pischke, 2009, sec. 8.2.2)."
            )
          ),
          c(
            tr("Escolha do teste", "Choosing the test"),
            tr("R² em FGLS e uso de Δ", "FGLS R² and using Δ"),
            tr("Ponte com painéis e DiD", "Panel and DiD bridge")
          )
        )
      )
    )
  )
}

mod_correlacao_serial_server <- function(id, modo) {
  shiny::moduleServer(id, function(input, output, session) {
    semente_atual <- shiny::reactiveVal(2045L)
    shiny::observeEvent(input$sortear, {
      semente_atual(semente_atual() + 1L)
    })

    base_z <- shiny::reactive({
      gerar_base_ts(250L, 2L, semente_atual())
    })

    n_deb <- shiny::debounce(shiny::reactive(input$n), 180)

    dados_sim <- shiny::reactive({
      shiny::req(input$regime_exog, n_deb(), is.finite(input$rho_u), is.finite(input$rho_x))
      simular_ar1_erros(
        n = n_deb(),
        beta0 = 1.0,
        beta1 = 1.5,
        rho_u = input$rho_u,
        rho_x = input$rho_x,
        regime = input$regime_exog,
        base_z = base_z()
      )
    })

    analise <- shiny::reactive({
      df <- dados_sim()
      shiny::req(input$regime_exog, input$q_bg, is.finite(input$g_nw))

      usa_ylag <- identical(input$regime_exog, "ylag_ar1")
      mod <- if (usa_ylag) {
        stats::lm(y ~ y_lag + x, data = df)
      } else {
        stats::lm(y ~ x, data = df)
      }

      diag <- diagnosticar_correlacao_serial(mod, lag_bg = input$q_bg)
      nw <- estimar_newey_west(mod, g = input$g_nw)

      X <- stats::model.matrix(mod)
      pw <- estimar_fgls_ar1(df$y, X, metodo = "pw")
      co <- estimar_fgls_ar1(df$y, X, metodo = "co")

      # Primeira diferença (com intercepto para acomodar deriva eventual, Wooldridge p. 430)
      df_d <- if (usa_ylag) {
        data.frame(dy = diff(df$y), dy_lag = diff(df$y_lag), dx = diff(df$x))
      } else {
        data.frame(dy = diff(df$y), dx = diff(df$x))
      }
      mod_d <- if (usa_ylag) {
        stats::lm(dy ~ dy_lag + dx, data = df_d)
      } else {
        stats::lm(dy ~ dx, data = df_d)
      }

      # Especificação dinamicamente completa (eq. 12.9) quando há y_{t-1} + erro AR(1)
      mod_ardl <- if (usa_ylag) {
        stats::lm(y ~ y_lag + y_lag2 + x + x_lag, data = df)
      } else {
        NULL
      }

      list(
        regime = input$regime_exog,
        g_nw = input$g_nw,
        mod = mod,
        diag = diag,
        nw = nw,
        pw = pw,
        co = co,
        mod_d = mod_d,
        mod_ardl = mod_ardl
      )
    })

    output$vb_dw <- shiny::renderText({
      a <- analise()
      txt <- fmt_num(a$diag$dw, 3)
      # DW exige exogeneidade estrita (Wooldridge, 2013, seção 12.2): falha sob retroalimentação e com yₜ₋₁
      if (identical(a$regime, "estrita")) txt else paste0(txt, tr(" (inválido)", " (invalid)"))
    })
    output$vb_ar1 <- shiny::renderText(fmt_p_app(analise()$diag$p_gen))
    output$vb_bg <- shiny::renderText(fmt_p_app(analise()$diag$p_bg))
    output$vb_lb <- shiny::renderText(fmt_p_app(analise()$diag$lb_p))

    output$tit_tabela <- shiny::renderText({
      tr(
        "Comparação de estimadores para β₁ (verdadeiro = 1,5000)",
        "Estimator comparison for β₁ (true = 1.5000)"
      )
    })

    output$grafico_residuos <- shiny::renderPlot({
      pal <- paleta_modo(modo())
      u <- stats::resid(analise()$mod)
      n <- length(u)

      df_g1 <- data.frame(x = seq_len(n), y = u)
      df_g2 <- data.frame(x = u[-n], y = u[-1L])

      p1 <- ggplot2::ggplot(df_g1, ggplot2::aes(x = x, y = y)) +
        ggplot2::geom_hline(yintercept = 0, linetype = "dashed", colour = pal$neutro) +
        ggplot2::geom_line(colour = pal$destaque, linewidth = 0.8) +
        ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
        ggplot2::labs(
          title = tr("Resíduos no tempo", "Residuals over time"),
          x = tr("Tempo (t)", "Time (t)"),
          y = expression(hat(u)[t])
        ) +
        tema_grafico(modo())

      p2 <- ggplot2::ggplot(df_g2, ggplot2::aes(x = x, y = y)) +
        ggplot2::geom_hline(yintercept = 0, linetype = "dashed", colour = pal$neutro) +
        ggplot2::geom_vline(xintercept = 0, linetype = "dashed", colour = pal$neutro) +
        ggplot2::geom_point(colour = pal$apoio, alpha = 0.80, size = 2.1) +
        ggplot2::geom_smooth(method = "lm", se = FALSE, formula = y ~ x, colour = pal$referencia, linewidth = 0.9) +
        ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
        ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
        ggplot2::labs(
          title = tr("Dispersão: atual vs. defasado", "Scatter: current vs. lagged"),
          x = expression(hat(u)[t - 1]),
          y = expression(hat(u)[t])
        ) +
        tema_grafico(modo())

      desenhar_paineis_grid(p1, p2, pal)
    }, bg = "transparent", alt = shiny::reactive({
      tr("Dois gráficos lado a lado: resíduos ao longo do tempo e dispersão dos resíduos contra sua primeira defasagem.", "Two side-by-side plots: residuals over time and scatter of residuals against their first lag.")
    }))

    output$tabela_metodos <- shiny::renderUI({
      a <- analise()
      s_ols <- summary(a$mod)$coefficients["x", ]
      s_nw <- a$nw[a$nw$termo == "x", ]
      s_pw <- a$pw$tabela[a$pw$tabela$termo == "x", ]
      s_co <- a$co$tabela[a$co$tabela$termo == "x", ]
      s_d <- summary(a$mod_d)$coefficients["dx", ]

      metodos <- c(
        tr("MQO (EP convencional)", "OLS (conventional SE)"),
        tr("MQO (EP Newey-West HAC)", "OLS (Newey-West HAC SE)"),
        tr("Prais-Winsten (FGLS)", "Prais-Winsten (FGLS)"),
        tr("Cochrane-Orcutt (FGLS)", "Cochrane-Orcutt (FGLS)"),
        tr("Primeira diferença (Δ)", "First difference (Δ)")
      )
      ests <- c(s_ols[["Estimate"]], s_nw$estimativa, s_pw$estimativa, s_co$estimativa, s_d[["Estimate"]])
      eps <- c(s_ols[["Std. Error"]], s_nw$ep, s_pw$ep, s_co$ep, s_d[["Std. Error"]])
      ts <- c(s_ols[["t value"]], s_nw$t_val, s_pw$t_val, s_co$t_val, s_d[["t value"]])
      ps <- c(s_ols[["Pr(>|t|)"]], s_nw$p_val, s_pw$p_val, s_co$p_val, s_d[["Pr(>|t|)"]])
      # Com yₜ₋₁, Δyₜ₋₁ se correlaciona com Δuₜ = uₜ − uₜ₋₁ e a primeira diferença fica inconsistente
      nota_d <- if (identical(a$regime, "ylag_ar1")) tr("inconsistente: Δyₜ₋₁ correlaciona com Δuₜ", "inconsistent: Δyₜ₋₁ correlates with Δuₜ") else "—"
      rhos <- c("—", paste0("g = ", a$g_nw), fmt_num(a$pw$rho, 3), fmt_num(a$co$rho, 3), nota_d)

      if (!is.null(a$mod_ardl)) {
        s_ardl <- summary(a$mod_ardl)$coefficients["x", ]
        metodos <- c(metodos, tr("ARDL completo (eq. 12.9: + yₜ₋₂, xₜ₋₁)", "Full ARDL (eq. 12.9: + yₜ₋₂, xₜ₋₁)"))
        ests <- c(ests, s_ardl[["Estimate"]])
        eps <- c(eps, s_ardl[["Std. Error"]])
        ts <- c(ts, s_ardl[["t value"]])
        ps <- c(ps, s_ardl[["Pr(>|t|)"]])
        rhos <- c(rhos, tr("completo", "complete"))
      }

      df_tab <- data.frame(
        metodo = metodos,
        est = fmt_num(ests, 4),
        ep = fmt_num(eps, 4),
        t_val = fmt_num(ts, 2),
        p_val = fmt_p_app(ps),
        rho_est = rhos
      )
      names(df_tab) <- c(
        tr("Método", "Method"),
        "β̂₁",
        tr("EP", "SE"),
        "t",
        tr("valor-p", "p-value"),
        tr("ρ̂ / janela / aviso", "ρ̂ / lag / warning")
      )
      tabela_html(df_tab, classes = c("", rep("num", 4L), "leitura"))
    })
  })
}
