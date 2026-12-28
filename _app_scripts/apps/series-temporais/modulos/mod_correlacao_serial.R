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
      shiny::sliderInput(
        ns("rho_u"), tr("Autocorrelação do erro AR(1) (ρ)", "AR(1) error autocorrelation (ρ)"),
        min = -0.85, max = 0.90, value = 0.70, step = 0.05
      ),
      shiny::sliderInput(
        ns("rho_x"), tr("Persistência de Xₜ (ρ_x)", "Persistence of Xₜ (ρ_x)"),
        min = 0.0, max = 0.90, value = 0.80, step = 0.05
      ),
      shiny::sliderInput(
        ns("g_nw"), tr("Janela Newey-West (g)", "Newey-West truncation lag (g)"),
        min = 0L, max = 10L, value = 4L, step = 1L
      ),
      shiny::sliderInput(
        ns("q_bg"), tr("Ordem Breusch-Godfrey / Ljung-Box", "Breusch-Godfrey / Ljung-Box order"),
        min = 1L, max = 6L, value = 3L, step = 1L
      ),
      shiny::checkboxInput(
        ns("incluir_ylag"),
        tr("Incluir yₜ₋₁ no modelo (viola exog. estrita)", "Include yₜ₋₁ in model (breaks strict exog.)"),
        value = FALSE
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
        title = tr("Teste AR(1) geral (p)", "General AR(1) test (p)"),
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
      bslib::card_header(tr("Resíduos ûₜ ao longo do tempo e dispersão ûₜ × ûₜ₋₁", "Residuals ûₜ over time and ûₜ × ûₜ₋₁ scatter")),
      bslib::card_body(shiny::plotOutput(ns("grafico_residuos"), height = "340px"))
    ),
    bslib::card(
      bslib::card_header(tr("Comparação de estimadores para β₁ (verdadeiro = 1,50): OLS, Newey-West (HAC), Prais-Winsten, Cochrane-Orcutt e Δ", "Estimator comparison for β₁ (true = 1.50): OLS, Newey-West (HAC), Prais-Winsten, Cochrane-Orcutt & Δ")),
      bslib::card_body(shiny::uiOutput(ns("tabela_metodos")))
    ),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(
          shiny::p(tr(
            "Sob correlação serial positiva nos erros (ρ > 0) e regressor Xₜ persistente (ρ_x > 0), o estimador OLS continua consistente sob exogeneidade contemporânea, mas os erros-padrão usuais subestimam a variância verdadeira de β̂₁ (Wooldridge, seção 12.1, eq. 12.4), inflando artificialmente as estatísticas t.",
            "Under positive serial correlation in the errors (ρ > 0) and a persistent regressor Xₜ (ρ_x > 0), OLS remains consistent under contemporaneous exogeneity, but standard OLS errors underestimate the true variance of β̂₁ (Wooldridge, sec. 12.1, eq. 12.4), artificially inflating t statistics."
          )),
          shiny::p(tr(
            "Os erros-padrão HAC de Newey-West (1987) corrigem a inferência do próprio OLS usando pesos de Bartlett até a defasagem g, sem exigir exogeneidade estrita. Já o FGLS (Prais-Winsten preserva t = 1 via √(1 − ρ̂²); Cochrane-Orcutt descarta t = 1) ganha eficiência quando todos os regressores são estritamente exógenos, mas torna-se inconsistente na presença de yₜ₋₁ com erro AR(1) (Wooldridge, eqs. 12.9 e 12.35).",
            "Newey-West (1987) HAC standard errors fix OLS inference using Bartlett weights up to lag g without requiring strict exogeneity. FGLS (Prais-Winsten keeps t = 1 via √(1 − ρ̂²); Cochrane-Orcutt drops t = 1) gains efficiency under strictly exogenous regressors, yet becomes inconsistent when yₜ₋₁ enters alongside AR(1) errors (Wooldridge, eqs. 12.9 and 12.35)."
          )),
          shiny::p(shiny::strong(tr("Experimente: ", "Try it: ")), tr(
            "eleve ρ para 0,80 e compare o erro-padrão do OLS convencional com o do Newey-West; depois marque \"Incluir yₜ₋₁ no modelo\" para observar como o FGLS se afasta de β₁ = 1,50 enquanto o teste de Breusch-Godfrey detecta a autocorrelação.",
            "raise ρ to 0.80 and compare conventional OLS standard errors with Newey-West; then check \"Include yₜ₋₁ in model\" to see FGLS drift away from β₁ = 1.50 while Breusch-Godfrey detects the autocorrelation."
          ))
        )
      ),
      cartao_cuidados(
        tr("Cuidados", "Watch out"),
        stats::setNames(
          list(
            tr(
              "Nunca use Durbin-Watson nem Prais-Winsten/Cochrane-Orcutt quando houver variável dependente defasada (yₜ₋₁) e suspeita de erro AR(1); prefira Breusch-Godfrey e HAC (Wooldridge, seções 12.2–12.3).",
              "Never rely on Durbin-Watson or Prais-Winsten/Cochrane-Orcutt when a lagged dependent variable (yₜ₋₁) is present with suspected AR(1) errors; prefer Breusch-Godfrey and HAC (Wooldridge, secs. 12.2–12.3)."
            ),
            tr(
              "Não compare o R² do Prais-Winsten/Cochrane-Orcutt (calculado em variáveis quase-diferenciadas) diretamente com o R² do OLS em níveis.",
              "Do not compare R² from Prais-Winsten/Cochrane-Orcutt (computed on quasi-differenced data) directly with OLS R² in levels."
            )
          ),
          c(
            tr("Modelos com yₜ₋₁", "Models with yₜ₋₁"),
            tr("Comparação de R²", "Comparing R²")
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
      gerar_base_ts(220L, 2L, semente_atual())
    })

    n_deb <- shiny::debounce(shiny::reactive(input$n), 200)

    dados_sim <- shiny::reactive({
      shiny::req(n_deb(), is.finite(input$rho_u), is.finite(input$rho_x))
      simular_ar1_erros(
        n = n_deb(),
        beta0 = 1.0,
        beta1 = 1.5,
        rho_u = input$rho_u,
        rho_x = input$rho_x,
        incluir_ylag = isTRUE(input$incluir_ylag),
        base_z = base_z()
      )
    })

    analise <- shiny::reactive({
      df <- dados_sim()
      shiny::req(input$q_bg, is.finite(input$g_nw))

      mod <- if (isTRUE(input$incluir_ylag)) {
        stats::lm(y ~ y_lag + x, data = df)
      } else {
        stats::lm(y ~ x, data = df)
      }

      diag <- diagnosticar_correlacao_serial(mod, lag_bg = input$q_bg)
      nw <- estimar_newey_west(mod, g = input$g_nw)

      X <- stats::model.matrix(mod)
      pw <- estimar_fgls_ar1(df$y, X, metodo = "pw")
      co <- estimar_fgls_ar1(df$y, X, metodo = "co")

      # Primeira diferença
      df_d <- if (isTRUE(input$incluir_ylag)) {
        data.frame(dy = diff(df$y), dy_lag = diff(df$y_lag), dx = diff(df$x))
      } else {
        data.frame(dy = diff(df$y), dx = diff(df$x))
      }
      mod_d <- if (isTRUE(input$incluir_ylag)) {
        stats::lm(dy ~ dy_lag + dx - 1, data = df_d)
      } else {
        stats::lm(dy ~ dx - 1, data = df_d)
      }

      list(mod = mod, diag = diag, nw = nw, pw = pw, co = co, mod_d = mod_d)
    })

    output$vb_dw <- shiny::renderText(fmt_num(analise()$diag$dw, 3))
    output$vb_ar1 <- shiny::renderText(fmt_p_app(analise()$diag$p_gen))
    output$vb_bg <- shiny::renderText(fmt_p_app(analise()$diag$p_bg))
    output$vb_lb <- shiny::renderText(fmt_p_app(analise()$diag$lb_p))

    output$grafico_residuos <- shiny::renderPlot({
      pal <- paleta_modo(modo())
      u <- stats::resid(analise()$mod)
      n <- length(u)

      df_g1 <- data.frame(
        x = seq_len(n),
        y = u,
        painel = tr("Resíduos ao longo do tempo", "Residuals over time")
      )
      df_g2 <- data.frame(
        x = u[-n],
        y = u[-1L],
        painel = tr("Dispersão: resíduo atual vs. defasado", "Scatter: current vs. lagged residual")
      )

      p1 <- ggplot2::ggplot(df_g1, ggplot2::aes(x = x, y = y)) +
        ggplot2::geom_hline(yintercept = 0, linetype = "dashed", colour = pal$neutro) +
        ggplot2::geom_line(colour = pal$destaque, linewidth = 0.8) +
        ggplot2::labs(title = df_g1$painel[1L], x = tr("Tempo (t)", "Time (t)"), y = expression(hat(u)[t])) +
        tema_grafico(modo())

      p2 <- ggplot2::ggplot(df_g2, ggplot2::aes(x = x, y = y)) +
        ggplot2::geom_hline(yintercept = 0, linetype = "dashed", colour = pal$neutro) +
        ggplot2::geom_vline(xintercept = 0, linetype = "dashed", colour = pal$neutro) +
        ggplot2::geom_point(colour = pal$apoio, alpha = 0.75, size = 2) +
        ggplot2::geom_smooth(method = "lm", se = FALSE, formula = y ~ x, colour = pal$referencia, linewidth = 0.85) +
        ggplot2::labs(title = df_g2$painel[1L], x = expression(hat(u)[t - 1]), y = expression(hat(u)[t])) +
        tema_grafico(modo())

      gridExtra_fallback <- function(a, b) {
        grid::grid.newpage()
        grid::pushViewport(grid::viewport(layout = grid::grid.layout(1L, 2L)))
        print(a, vp = grid::viewport(layout.pos.row = 1L, layout.pos.col = 1L))
        print(b, vp = grid::viewport(layout.pos.row = 1L, layout.pos.col = 2L))
      }
      gridExtra_fallback(p1, p2)
    }, alt = shiny::reactive({
      tr("Dois gráficos lado a lado: resíduos ao longo do tempo e dispersão dos resíduos contra sua primeira defasagem.", "Two side-by-side plots: residuals over time and scatter of residuals against their first lag.")
    }))

    output$tabela_metodos <- shiny::renderUI({
      a <- analise()
      s_ols <- summary(a$mod)$coefficients["x", ]
      s_nw <- a$nw[a$nw$termo == "x", ]
      s_pw <- a$pw$tabela[a$pw$tabela$termo == "x", ]
      s_co <- a$co$tabela[a$co$tabela$termo == "x", ]
      s_d <- summary(a$mod_d)$coefficients["dx", ]

      df_tab <- data.frame(
        metodo = c(
          tr("OLS (EP convencional)", "OLS (conventional SE)"),
          tr("OLS (EP Newey-West HAC)", "OLS (Newey-West HAC SE)"),
          tr("Prais-Winsten (FGLS)", "Prais-Winsten (FGLS)"),
          tr("Cochrane-Orcutt (FGLS)", "Cochrane-Orcutt (FGLS)"),
          tr("Primeira diferença (Δ)", "First difference (Δ)")
        ),
        est = fmt_num(c(s_ols[["Estimate"]], s_nw$estimativa, s_pw$estimativa, s_co$estimativa, s_d[["Estimate"]]), 4),
        ep = fmt_num(c(s_ols[["Std. Error"]], s_nw$ep, s_pw$ep, s_co$ep, s_d[["Std. Error"]]), 4),
        t_val = fmt_num(c(s_ols[["t value"]], s_nw$t_val, s_pw$t_val, s_co$t_val, s_d[["t value"]]), 2),
        p_val = fmt_p_app(c(s_ols[["Pr(>|t|)"]], s_nw$p_val, s_pw$p_val, s_co$p_val, s_d[["Pr(>|t|)"]])),
        rho_est = c("—", paste0("g = ", input$g_nw), fmt_num(a$pw$rho, 3), fmt_num(a$co$rho, 3), "—")
      )
      names(df_tab) <- c(
        tr("Método", "Method"),
        "β̂₁",
        tr("EP", "SE"),
        "t",
        tr("valor-p", "p-value"),
        tr("ρ̂ / janela", "ρ̂ / lag")
      )
      tabela_html(df_tab, classes = c("", rep("num", 4L), "leitura"))
    })
  })
}
