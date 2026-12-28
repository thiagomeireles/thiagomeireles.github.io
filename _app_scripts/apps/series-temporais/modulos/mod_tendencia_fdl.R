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
            c("linear", "quadratica", "exponencial"),
            c(
              tr("Linear (t)", "Linear (t)"),
              tr("Quadrática (t e t²)", "Quadratic (t and t²)"),
              tr("Exponencial em log(Yₜ)", "Exponential in log(Yₜ)")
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
          ns("efeito_x"), tr("Efeito verdadeiro de Xₜ", "True effect of Xₜ"),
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
          shiny::p(
            if (identical(idioma, "en")) {
              shiny::tagList(
                "Economic and social series observed over time often share deterministic trends or seasonal cycles. ",
                "Wooldridge (2013, sec. 10.5, Examples 10.7 and 10.8) shows that regressing Yₜ on Xₜ without temporal controls produces ",
                "spurious slopes and inflated R² even when the structural effect is zero. By Frisch and Waugh (1933) and Lovell (1963), ",
                "including the proper trend specification—linear t (eq. 10.24), quadratic t + t² (eq. 10.29), or log(Yₜ) under constant ",
                "proportional growth (eq. 10.26; Morettin & Bussab, 2010, sec. 16.6.2)—alongside (m − 1) seasonal ",
                shiny::em("dummies"), " (eq. 10.41) is algebraically identical to ", shiny::em("detrending"),
                " and deseasonalizing every series first, although association after temporal filtering still requires ",
                shiny::em("ceteris paribus"), " exogeneity to support a causal reading."
              )
            } else {
              shiny::tagList(
                "Séries econômicas e sociais acompanhadas ao longo do tempo costumam compartilhar tendências determinísticas ou ciclos sazonais. ",
                "Wooldridge (2013, seção 10.5, Exemplos 10.7 e 10.8) mostra que regredir Yₜ em Xₜ sem controles temporais gera inclinações ",
                "espúrias e R² artificialmente alto mesmo quando o efeito estrutural é nulo. Pelos resultados de Frisch e Waugh (1933) e ",
                "Lovell (1963), incluir a forma funcional adequada da tendência — linear em t (eq. 10.24), quadrática em t e t² (eq. 10.29) ou ",
                "linear em log(Yₜ) sob taxa de crescimento constante (eq. 10.26; Morettin e Bussab, 2010, seção 16.6.2) — junto de (m − 1) ",
                shiny::em("dummies"), " sazonais (eq. 10.41) equivale algebricamente a aplicar ", shiny::em("detrending"),
                " e dessazonalização prévios em todas as séries, ainda que a associação residual exija exogeneidade ",
                shiny::em("ceteris paribus"), " para sustentar leitura causal."
              )
            }
          ),
          shiny::p(
            if (identical(idioma, "en")) {
              shiny::tagList(
                "When Zₜ affects Yₜ over several periods, the finite distributed lag model FDL(q) separates the immediate ",
                "impact propensity δ₀ from the long-run propensity LRP = δ₀ + δ₁ + … + δ_q after a permanent one-unit shift (Wooldridge, 2013, ",
                "eqs. 10.6–10.7). Since consecutive lags Zₜ, Zₜ₋₁, … are typically collinear, the model is reparameterized in differences ",
                "(Zₜ₋ⱼ − Zₜ) so that OLS delivers the standard error of the LRP directly (Example 10.4), without truncating inference to ",
                "imprecise individual lags."
              )
            } else {
              shiny::tagList(
                "Quando Zₜ afeta Yₜ ao longo de vários períodos, o modelo de defasagens distribuídas finitas FDL(q) separa a propensão de ",
                "impacto imediato δ₀ da propensão de longo prazo LRP = δ₀ + δ₁ + … + δ_q após uma mudança permanente de uma unidade ",
                "(Wooldridge, 2013, eqs. 10.6–10.7). Uma vez que Zₜ, Zₜ₋₁, … costumam exibir forte colinearidade, optou-se pela ",
                "reparametrização em diferenças (Zₜ₋ⱼ − Zₜ) para obter diretamente o erro-padrão de LRP via MQO (Exemplo 10.4), ",
                "evitando depender da precisão individual de cada defasagem."
              )
            }
          ),
          shiny::p(
            shiny::strong(tr("Experimente: ", "Try it: ")),
            tr(
              "com efeito verdadeiro em 0,0 e amplitude sazonal em 0, alterne a forma da tendência para \"Quadrática (t e t²)\": como as duas séries agora só dividem a curvatura, controlar apenas t linear (Especificação 2) ainda deixa viés em β̂ₓ, enquanto a Especificação 3, com t², leva β̂ₓ para perto de zero e derruba o R² líquido. Volte a amplitude para 1,5 e veja que, mesmo na tendência linear, a Especificação 2 erra porque X e Y também dividem a sazonalidade. Em seguida, mude para FDL e suba ρ_z até 0,90: os intervalos individuais de δ̂ⱼ alargam, enquanto o EP da LRP diminui.",
              "with the true effect at 0.0 and seasonal amplitude at 0, switch trend shape to \"Quadratic (t and t²)\": since the two series now share only the curvature, controlling for linear t alone (Specification 2) still leaves bias in β̂ₓ, whereas Specification 3, with t², brings β̂ₓ close to zero and collapses detrended R². Set the amplitude back to 1.5 and note that, even with a linear trend, Specification 2 misses because X and Y also share seasonality. Next, switch to FDL and raise ρ_z to 0.90: the individual δ̂ⱼ intervals widen while the SE of the LRP shrinks."
            )
          )
        )
      ),
      cartao_cuidados(
        tr("Cuidados", "Watch out"),
        stats::setNames(
          list(
            tr(
              "Como SST/(n − 1) cresce com a tendência de Yₜ, avalie a qualidade do ajuste pelo R² líquido calculado sobre Ÿₜ filtrado, mas mantenha sempre os R² originais na fórmula de testes F conjuntos (Wooldridge, 2013, eqs. 10.39–10.40).",
              "Because SST/(n − 1) inflates when Yₜ trends, judge goodness of fit via the detrended R² computed on filtered Ÿₜ, while keeping the original R² values in joint F-test formulas (Wooldridge, 2013, eqs. 10.39–10.40)."
            ),
            tr(
              "O não-viesamento em amostras finitas (Teorema 10.1) exige exogeneidade estrita TS.3 (eq. 10.9): uₜ não pode se correlacionar com Xₛ passado, presente nem futuro, o que exclui retroalimentação de choques atuais sobre escolhas futuras de X.",
              "Finite-sample unbiasedness (Theorem 10.1) requires strict exogeneity TS.3 (eq. 10.9): uₜ must be uncorrelated with past, current, and future Xₛ, ruling out feedback from current shocks to future X."
            ),
            tr(
              "Se o efeito dinâmico não se esgota em poucas defasagens q, modelos FDL longos consomem graus de liberdade; nesses casos, Wooldridge (2013, seção 18.1) recorre a defasagens infinitas geométricas (Koyck, eq. 18.7) ou racionais (RDL, eq. 18.16).",
              "When dynamic effects do not die out within a small lag order q, long FDL specifications exhaust degrees of freedom; Wooldridge (2013, sec. 18.1) then turns to geometric/Koyck (eq. 18.7) or rational distributed lags (RDL, eq. 18.16)."
            )
          ),
          c(
            tr("R² sob tendência", "R² under trends"),
            tr("Exogeneidade estrita", "Strict exogeneity"),
            tr("Horizonte de defasagens", "Lag truncation")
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
      gerar_base_ts(220L, 2L, semente_atual())
    })

    n_deb <- shiny::debounce(shiny::reactive(input$n), 180)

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
      list(df = df, aj = ajustar_tendencia_sazonal(df, input$tipo_tend))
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
      else tr("Impacto δ̂₀ (EP)", "Impact δ̂₀ (SE)")
    })
    output$tit_vb2 <- shiny::renderText({
      if (input$submodo == "tendencia") tr("β̂ₓ completo (tend. + saz.)", "Full β̂ₓ (trend + seas.)")
      else tr("Longo prazo LRP (EP)", "Long-run LRP (SE)")
    })
    output$tit_vb3 <- shiny::renderText({
      if (input$submodo == "tendencia") tr("R² bruto vs. líquido", "Raw vs. detrended R²")
      else tr("LRP verdadeira", "True LRP")
    })
    output$tit_vb4 <- shiny::renderText({
      if (input$submodo == "tendencia") tr("Teste F sazonal (p)", "Seasonal F test (p)")
      else tr("Teste F das defasagens (p)", "Joint lag F test (p)")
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
        paste0(fmt_num(aj$completo$r2, 3), " / ", fmt_num(aj$r2_detrend, 3))
      } else {
        fmt_num(res_fdl()$lrp_verd, 3)
      }
    })
    output$vb4 <- shiny::renderText({
      if (input$submodo == "tendencia") {
        fmt_p_app(res_tend()$aj$p_saz)
      } else {
        fmt_p_app(res_fdl()$p_conj)
      }
    })

    output$tit_grafico <- shiny::renderText({
      if (input$submodo == "tendencia") {
        if (identical(input$tipo_tend, "exponencial")) {
          tr("Séries observadas Yₜ (crescimento exponencial) e Xₜ ao longo do tempo", "Observed series Yₜ (exponential growth) and Xₜ over time")
        } else {
          tr("Séries observadas Yₜ e Xₜ ao longo do tempo", "Observed series Yₜ and Xₜ over time")
        }
      } else {
        tr("Distribuição de defasagens estimada (δ̂ⱼ com IC 95%) vs. verdadeira (δⱼ)", "Estimated lag distribution (δ̂ⱼ with 95% CI) vs. true (δⱼ)")
      }
    })

    output$tit_tabela <- shiny::renderText({
      if (input$submodo == "tendencia") {
        tr("Comparação entre regressão ingênua, com tendência linear e com tendência + sazonalidade", "Comparison across naive, linear-trend, and full trend + seasonal regressions")
      } else {
        tr("Multiplicadores defasados e efeito cumulativo até o horizonte j", "Lagged multipliers and cumulative effect up to horizon j")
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
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          ggplot2::labs(
            x = tr("Tempo (t)", "Time (t)"),
            y = tr("Valor observado", "Observed value"),
            colour = NULL
          ) +
          tema_grafico(modo()) +
          ggplot2::theme(legend.position = "top")
      } else {
        r <- res_fdl()
        df_def <- r$tabela_defasagens
        sub_txt <- com_cores(
          tr(
            "Barras {destaque_f_pl}: efeito estimado (hastes = IC 95% t) | Pontos {referencia_pl}: valor verdadeiro",
            "{Destaque} bars: estimated effect (whiskers = 95% t CI) | {Referencia} dots: true value"
          ),
          modo()
        )
        ggplot2::ggplot(df_def, ggplot2::aes(x = lag)) +
          ggplot2::geom_hline(yintercept = 0, linetype = "dashed", colour = pal$neutro) +
          ggplot2::geom_col(ggplot2::aes(y = delta_est), fill = pal$destaque, alpha = 0.80, width = 0.52) +
          ggplot2::geom_errorbar(
            ggplot2::aes(ymin = ic_inf, ymax = ic_sup),
            width = 0.18, colour = pal$texto, linewidth = 0.65
          ) +
          ggplot2::geom_line(ggplot2::aes(y = delta_verd), colour = pal$referencia, linetype = "dotted", linewidth = 0.85) +
          ggplot2::geom_point(ggplot2::aes(y = delta_verd), colour = pal$referencia, size = 3.2) +
          ggplot2::scale_x_continuous(breaks = df_def$lag) +
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          ggplot2::labs(
            subtitle = sub_txt,
            x = tr("Defasagem (j)", "Lag (j)"),
            y = tr("Multiplicador defasado", "Lag multiplier")
          ) +
          tema_grafico(modo())
      }
    }, bg = "transparent", alt = shiny::reactive({
      if (input$submodo == "tendencia") {
        tr("Gráfico de linhas das séries temporais Yₜ e Xₜ ao longo do tempo.", "Line chart of time series Yₜ and Xₜ over time.")
      } else {
        tr("Gráfico de barras dos coeficientes defasados estimados com intervalos t de 95% e pontos dos valores verdadeiros.", "Bar chart of estimated lag coefficients with 95% t intervals and dots for true values.")
      }
    }))

    output$tabela_resumo <- shiny::renderUI({
      if (input$submodo == "tendencia") {
        aj <- res_tend()$aj
        tab <- rbind(aj$ingenuo, aj$tend, aj$completo)
        rot_mod3 <- if (identical(aj$tipo_tend, "quadratica")) {
          tr("3. Completo (Y ~ X + t + t² + trimestres)", "3. Full (Y ~ X + t + t² + quarters)")
        } else if (identical(aj$tipo_tend, "exponencial")) {
          tr("3. Completo (log(Y) ~ X + t + trimestres)", "3. Full (log(Y) ~ X + t + quarters)")
        } else {
          tr("3. Completo (Y ~ X + t + trimestres)", "3. Full (Y ~ X + t + quarters)")
        }
        rot_mod12 <- if (identical(aj$tipo_tend, "exponencial")) {
          c(tr("1. Ingênuo (log(Y) ~ X)", "1. Naive (log(Y) ~ X)"),
            tr("2. Tendência linear (log(Y) ~ X + t)", "2. Linear trend (log(Y) ~ X + t)"))
        } else {
          c(tr("1. Ingênuo (Y ~ X)", "1. Naive (Y ~ X)"),
            tr("2. Tendência linear (Y ~ X + t)", "2. Linear trend (Y ~ X + t)"))
        }
        df_show <- data.frame(
          modelo = c(rot_mod12, rot_mod3),
          beta = fmt_num(tab$beta_x, 4),
          ep = fmt_num(tab$ep_x, 4),
          t_val = fmt_num(tab$t_x, 2),
          p_val = fmt_p_app(tab$p_x),
          r2 = fmt_num(tab$r2, 4),
          r2_liq = c("—", fmt_num(tab$r2_detrend[2L], 4), fmt_num(tab$r2_detrend[3L], 4))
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
        r <- res_fdl()
        df_def <- r$tabela_defasagens
        df_show <- data.frame(
          lag = c(paste0("j = ", df_def$lag), tr("LRP (soma)", "LRP (sum)")),
          est = fmt_num(c(df_def$delta_est, r$lrp_est), 4),
          ep = fmt_num(c(df_def$ep_est, r$lrp_ep), 4),
          ic = c(
            fmt_ic(df_def$ic_inf, df_def$ic_sup, 3),
            fmt_ic(r$lrp_est - r$t_crit * r$lrp_ep, r$lrp_est + r$t_crit * r$lrp_ep, 3)
          ),
          verd = fmt_num(c(df_def$delta_verd, r$lrp_verd), 4),
          cum_est = c(fmt_num(df_def$cum_est, 4), "—")
        )
        names(df_show) <- c(
          tr("Defasagem", "Lag"),
          tr("Estimado δ̂ⱼ", "Estimated δ̂ⱼ"),
          tr("EP", "SE"),
          tr("IC 95%", "95% CI"),
          tr("Verdadeiro δⱼ", "True δⱼ"),
          tr("Acumulado est.", "Est. cumulative")
        )
        tabela_html(df_show, classes = c("", rep("num", 5L)))
      }
    })
  })
}
