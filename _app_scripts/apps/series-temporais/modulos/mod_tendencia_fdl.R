# =============================================================================
# Script:  mod_tendencia_fdl.R (Aba 1: Tendência, sazonalidade e FDL)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-28
#
# Entrada:
#   - _app_scripts/apps/series-temporais/modulos/dados.R
# Saída:
#   - UI e server do módulo de tendência, sazonalidade e defasagens distribuídas
# =============================================================================

mod_tendencia_fdl_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 310,
      shiny::radioButtons(
        ns("submodo"),
        tr("Foco da análise", "Analysis focus"),
        choices = stats::setNames(
          c("tendencia", "fdl"),
          c(
            tr("Tendência e sazonalidade", "Trend & seasonality"),
            tr("Defasagens distribuídas (FDL)", "Distributed lags (FDL)")
          )
        ),
        selected = "tendencia"
      ),
      shiny::conditionalPanel(
        condition = "input.submodo == 'tendencia'",
        ns = ns,
        shiny::selectInput(
          ns("tipo_tend"),
          tr("Forma da tendência", "Trend shape"),
          choices = stats::setNames(
            c("linear", "exponencial", "quadratica"),
            c(
              tr("Linear", "Linear"),
              tr("Exponencial", "Exponential"),
              tr("Quadrática", "Quadratic")
            )
          ),
          selected = "linear"
        ),
        shiny::sliderInput(
          ns("beta_t"), tr("Inclinação da tendência", "Trend slope"),
          min = -0.15, max = 0.15, value = 0.08, step = 0.01
        ),
        shiny::sliderInput(
          ns("amp_saz"), tr("Amplitude sazonal", "Seasonal amplitude"),
          min = 0.0, max = 3.0, value = 1.5, step = 0.25
        ),
        shiny::sliderInput(
          ns("efeito_x"), tr("Efeito verdadeiro de Xₜ em Yₜ", "True effect of Xₜ on Yₜ"),
          min = -1.5, max = 1.5, value = 0.0, step = 0.1
        )
      ),
      shiny::conditionalPanel(
        condition = "input.submodo == 'fdl'",
        ns = ns,
        shiny::sliderInput(
          ns("q_lag"), tr("Ordem máxima de defasagem (q)", "Maximum lag order (q)"),
          min = 1L, max = 6L, value = 3L, step = 1L
        ),
        shiny::sliderInput(
          ns("delta0"), tr("Propensão de impacto (δ₀)", "Impact propensity (δ₀)"),
          min = 0.1, max = 2.0, value = 0.8, step = 0.1
        ),
        shiny::sliderInput(
          ns("rho_decai"), tr("Decaimento das defasagens", "Lag decay factor"),
          min = 0.0, max = 0.85, value = 0.55, step = 0.05
        ),
        shiny::sliderInput(
          ns("rho_z"), tr("Persistência de Zₜ (ρ_z)", "Persistence of Zₜ (ρ_z)"),
          min = 0.0, max = 0.90, value = 0.70, step = 0.05
        )
      ),
      shiny::sliderInput(
        ns("n"), tr("Períodos observados (n)", "Observed periods (n)"),
        min = 40L, max = 160L, value = 80L, step = 10L
      ),
      shiny::actionButton(ns("sortear"), tr("Nova série", "New series"), class = "btn-outline-primary w-100")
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
      bslib::card_body(
        shiny::plotOutput(ns("grafico_principal"), height = "370px")
      )
    ),
    bslib::card(
      bslib::card_header(shiny::textOutput(ns("tit_tabela"))),
      bslib::card_body(shiny::uiOutput(ns("tabela_resumo")))
    ),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(
          shiny::p(tr(
            "Quando duas séries compartilham uma tendência temporal ou padrão sazonal, uma regressão simples de Yₜ em Xₜ pode produzir coeficientes grandes e R² elevado mesmo sem relação estrutural entre elas (Wooldridge, seção 10.5, Exemplo 10.7). Incluir t e (m − 1) dummies sazonais equivale a remover tendência e sazonalidade de todas as variáveis antes da estimação.",
            "When two series share a time trend or seasonal pattern, a simple regression of Yₜ on Xₜ can yield large coefficients and high R² even with no structural link between them (Wooldridge, sec. 10.5, Example 10.7). Adding t and (m − 1) seasonal dummies is equivalent to detrending and deseasonalizing every variable before estimation."
          )),
          shiny::p(tr(
            "Em modelos de defasagens distribuídas finitas (FDL), uma mudança permanente de uma unidade em Zₜ gera um impacto imediato δ₀ e um efeito acumulado de longo prazo LRP = δ₀ + δ₁ + … + δ_q (Wooldridge, eqs. 10.6–10.7). Como Zₜ, Zₜ₋₁, … costumam ser altamente colineares, a reparametrização em diferenças (zₜ₋ⱼ − zₜ) entrega diretamente o erro-padrão da LRP.",
            "In finite distributed lag (FDL) models, a permanent one-unit change in Zₜ generates an immediate impact δ₀ and a long-run propensity LRP = δ₀ + δ₁ + … + δ_q (Wooldridge, eqs. 10.6–10.7). Because Zₜ, Zₜ₋₁, … are often highly collinear, reparameterizing into differences (zₜ₋ⱼ − zₜ) directly yields the standard error of the LRP."
          )),
          shiny::p(shiny::strong(tr("Experimente: ", "Try it: ")), tr(
            "mantenha o efeito verdadeiro de Xₜ em zero com tendência forte e compare o R² bruto da regressão ingênua com o R² após controlar t e os trimestres; depois mude para FDL e eleve ρ_z para ver como a multicolinearidade amplia os erros-padrão individuais sem impedir o cálculo da LRP.",
            "keep the true effect of Xₜ at zero under a strong trend and compare the raw R² of the naive regression with the detrended R² after controlling for t and quarters; then switch to FDL and raise ρ_z to see how multicollinearity inflates individual standard errors without preventing estimation of the LRP."
          ))
        )
      ),
      cartao_cuidados(
        tr("Cuidados", "Watch out"),
        stats::setNames(
          list(
            tr(
              "R² bruto superestima o ajuste quando Yₜ tem tendência; avalie o R² sobre Ÿₜ após detrending, mas mantenha o R² original nos testes F (Wooldridge, eqs. 10.39–10.40).",
              "Raw R² overstates fit when Yₜ trends; evaluate R² on detrended Ÿₜ, while keeping the original R² for F tests (Wooldridge, eqs. 10.39–10.40)."
            ),
            tr(
              "O não-viesamento em amostras finitas (Teorema 10.1) exige exogeneidade estrita TS.3: uₜ não pode se correlacionar com Xₛ passado, presente nem futuro (sem retroalimentação).",
              "Finite-sample unbiasedness (Theorem 10.1) requires strict exogeneity TS.3: uₜ must be uncorrelated with past, current, and future Xₛ (no feedback)."
            )
          ),
          c(
            tr("R² em tendência", "R² with trends"),
            tr("Exogeneidade estrita", "Strict exogeneity")
          )
        )
      )
    )
  )
}

mod_tendencia_fdl_server <- function(id, modo) {
  shiny::moduleServer(id, function(input, output, session) {
    semente_atual <- shiny::reactiveVal(2041L)
    shiny::observeEvent(input$sortear, {
      semente_atual(semente_atual() + 1L)
    })

    base_z <- shiny::reactive({
      gerar_base_ts(200L, 2L, semente_atual())
    })

    n_deb <- shiny::debounce(shiny::reactive(input$n), 200)

    res_tend <- shiny::reactive({
      shiny::req(input$submodo == "tendencia", n_deb(), input$tipo_tend,
                 is.finite(input$beta_t), is.finite(input$amp_saz), is.finite(input$efeito_x))
      df <- simular_tendencia_sazonal(
        n = n_deb(),
        tipo_tend = input$tipo_tend,
        beta_t = input$beta_t,
        amp_saz = input$amp_saz,
        efeito_x = input$efeito_x,
        base_z = base_z()
      )
      list(df = df, aj = ajustar_tendencia_sazonal(df))
    })

    res_fdl <- shiny::reactive({
      shiny::req(input$submodo == "fdl", n_deb(), input$q_lag,
                 is.finite(input$delta0), is.finite(input$rho_decai), is.finite(input$rho_z))
      simular_fdl(
        n = n_deb(),
        q = input$q_lag,
        delta0 = input$delta0,
        rho_decai = input$rho_decai,
        rho_z = input$rho_z,
        base_z = base_z()
      )
    })

    output$tit_vb1 <- shiny::renderText({
      if (input$submodo == "tendencia") tr("β̂ₓ ingênuo (sem t)", "Naive β̂ₓ (no t)")
      else tr("Impacto (δ̂₀)", "Impact (δ̂₀)")
    })
    output$tit_vb2 <- shiny::renderText({
      if (input$submodo == "tendencia") tr("β̂ₓ controlado (t + saz.)", "Controlled β̂ₓ (t + seas.)")
      else tr("Longo prazo (LRP)", "Long-run (LRP)")
    })
    output$tit_vb3 <- shiny::renderText({
      if (input$submodo == "tendencia") tr("R² ingênuo vs. líquido", "Naive vs. detrended R²")
      else tr("LRP verdadeira", "True LRP")
    })
    output$tit_vb4 <- shiny::renderText({
      if (input$submodo == "tendencia") tr("Teste F sazonal (p)", "Seasonal F test (p)")
      else tr("R² do FDL", "FDL R²")
    })

    output$vb1 <- shiny::renderText({
      if (input$submodo == "tendencia") {
        fmt_num(res_tend()$aj$ingenuo$beta_x, 3)
      } else {
        r <- res_fdl()
        paste0(fmt_num(r$impacto_est, 3), " (", fmt_num(r$impacto_ep, 2), ")")
      }
    })
    output$vb2 <- shiny::renderText({
      if (input$submodo == "tendencia") {
        fmt_num(res_tend()$aj$completo$beta_x, 3)
      } else {
        r <- res_fdl()
        paste0(fmt_num(r$lrp_est, 3), " (", fmt_num(r$lrp_ep, 2), ")")
      }
    })
    output$vb3 <- shiny::renderText({
      if (input$submodo == "tendencia") {
        aj <- res_tend()$aj
        paste0(fmt_num(aj$ingenuo$r2, 3), " / ", fmt_num(aj$r2_detrend, 3))
      } else {
        fmt_num(res_fdl()$lrp_verd, 3)
      }
    })
    output$vb4 <- shiny::renderText({
      if (input$submodo == "tendencia") {
        fmt_p_app(res_tend()$aj$p_saz)
      } else {
        fmt_num(res_fdl()$r2, 3)
      }
    })

    output$tit_grafico <- shiny::renderText({
      if (input$submodo == "tendencia") {
        tr("Séries observadas Yₜ e Xₜ ao longo do tempo", "Observed series Yₜ and Xₜ over time")
      } else {
        tr("Distribuição de defasagens estimada (δ̂ⱼ) vs. verdadeira (δⱼ)", "Estimated lag distribution (δ̂ⱼ) vs. true (δⱼ)")
      }
    })

    output$tit_tabela <- shiny::renderText({
      if (input$submodo == "tendencia") {
        tr("Comparação entre regressão ingênua, com tendência e com dummies sazonais", "Comparison across naive, trend-adjusted, and seasonal dummy regressions")
      } else {
        tr("Coeficientes defasados e efeito cumulativo até o horizonte j", "Lagged coefficients and cumulative effect up to horizon j")
      }
    })

    output$grafico_principal <- shiny::renderPlot({
      pal <- paleta_modo(modo())
      if (input$submodo == "tendencia") {
        df <- res_tend()$df
        df_plot <- data.frame(
          t = rep(df$t, 2L),
          valor = c(df$y, df$x),
          serie = factor(
            rep(c("Y", "X"), each = nrow(df)),
            levels = c("Y", "X"),
            labels = c(tr("Série dependente (Y)", "Dependent series (Y)"),
                       tr("Explicativa (X)", "Explanatory series (X)"))
          )
        )
        ggplot2::ggplot(df_plot, ggplot2::aes(x = t, y = valor, colour = serie)) +
          ggplot2::geom_line(linewidth = 0.85) +
          ggplot2::scale_colour_manual(values = c(pal$destaque, pal$referencia)) +
          ggplot2::labs(
            x = tr("Tempo (t)", "Time (t)"),
            y = tr("Valor observado", "Observed value"),
            colour = NULL
          ) +
          tema_grafico(modo()) +
          ggplot2::theme(legend.position = "top")
      } else {
        df_def <- res_fdl()$tabela_defasagens
        df_def$ic_inf <- df_def$delta_est - 1.96 * df_def$ep_est
        df_def$ic_sup <- df_def$delta_est + 1.96 * df_def$ep_est
        ggplot2::ggplot(df_def, ggplot2::aes(x = lag)) +
          ggplot2::geom_hline(yintercept = 0, linetype = "dashed", colour = pal$neutro) +
          ggplot2::geom_col(ggplot2::aes(y = delta_est), fill = pal$destaque, alpha = 0.78, width = 0.55) +
          ggplot2::geom_errorbar(
            ggplot2::aes(ymin = ic_inf, ymax = ic_sup),
            width = 0.2, colour = pal$texto, linewidth = 0.6
          ) +
          ggplot2::geom_point(ggplot2::aes(y = delta_verd), colour = pal$referencia, size = 3) +
          ggplot2::geom_line(ggplot2::aes(y = delta_verd), colour = pal$referencia, linetype = "dotted", linewidth = 0.8) +
          ggplot2::scale_x_continuous(breaks = df_def$lag) +
          ggplot2::labs(
            x = tr("Defasagem j", "Lag j"),
            y = tr("Efeito estimado (barra, IC 95%) vs. verdadeiro (ponto)", "Estimated effect (bar, 95% CI) vs. true (dot)")
          ) +
          tema_grafico(modo())
      }
    }, alt = shiny::reactive({
      if (input$submodo == "tendencia") {
        tr("Gráfico de linhas das séries temporais Yₜ e Xₜ ao longo do tempo.", "Line chart of time series Yₜ and Xₜ over time.")
      } else {
        tr("Gráfico de barras dos coeficientes defasados estimados com intervalos de 95% e pontos dos valores verdadeiros.", "Bar chart of estimated lag coefficients with 95% intervals and dots for true values.")
      }
    }))

    output$tabela_resumo <- shiny::renderUI({
      if (input$submodo == "tendencia") {
        aj <- res_tend()$aj
        tab <- rbind(aj$ingenuo, aj$tend, aj$completo)
        df_show <- data.frame(
          modelo = c(
            tr("1. Ingênuo (Y ~ X)", "1. Naive (Y ~ X)"),
            tr("2. Com tendência (Y ~ X + t)", "2. With trend (Y ~ X + t)"),
            tr("3. Completo (Y ~ X + t + trimestres)", "3. Full (Y ~ X + t + quarters)")
          ),
          beta = fmt_num(tab$beta_x, 4),
          ep = fmt_num(tab$ep_x, 4),
          t_val = fmt_num(tab$t_x, 2),
          p_val = fmt_p_app(tab$p_x),
          r2 = fmt_num(tab$r2, 4),
          r2_liq = c("—", "—", fmt_num(tab$r2_detrend[3L], 4))
        )
        names(df_show) <- c(
          tr("Especificação", "Specification"),
          "β̂ₓ",
          tr("EP", "SE"),
          "t",
          tr("valor-p", "p-value"),
          "R²",
          tr("R² líquido", "Detrended R²")
        )
        tabela_html(df_show, classes = c("", rep("num", 6L)))
      } else {
        df_def <- res_fdl()$tabela_defasagens
        df_show <- data.frame(
          lag = paste0("j = ", df_def$lag),
          est = fmt_num(df_def$delta_est, 4),
          ep = fmt_num(df_def$ep_est, 4),
          verd = fmt_num(df_def$delta_verd, 4),
          cum_est = fmt_num(df_def$cum_est, 4),
          cum_verd = fmt_num(df_def$cum_verd, 4)
        )
        names(df_show) <- c(
          tr("Defasagem", "Lag"),
          tr("Estimado δ̂ⱼ", "Estimated δ̂ⱼ"),
          tr("EP", "SE"),
          tr("Verdadeiro δⱼ", "True δⱼ"),
          tr("Acumulado est.", "Est. cumulative"),
          tr("Acumulado verd.", "True cumulative")
        )
        tabela_html(df_show, classes = c("", rep("num", 5L)))
      }
    })
  })
}
