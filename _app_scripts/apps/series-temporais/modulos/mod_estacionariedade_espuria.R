# =============================================================================
# Script:  mod_estacionariedade_espuria.R (Aba 2: Estacionariedade e espúria)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-28
#
# Entrada:
#   - _app_scripts/apps/series-temporais/modulos/dados.R
# Saída:
#   - UI e server do módulo de estacionariedade, ACF/PACF, ADF e regressão espúria
# =============================================================================

mod_estacionariedade_espuria_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 310,
      shiny::radioButtons(
        ns("submodo"),
        tr("Foco da análise", "Analysis focus"),
        choices = stats::setNames(
          c("processo", "espuria"),
          c(
            tr("Processos, ACF/PACF e DF/ADF", "Processes, ACF/PACF & DF/ADF"),
            tr("Experimento de regressão espúria", "Spurious regression experiment")
          )
        ),
        selected = "processo"
      ),
      shiny::conditionalPanel(
        condition = "input.submodo == 'processo'",
        ns = ns,
        shiny::selectInput(
          ns("tipo_proc"),
          tr("Processo gerador", "Generating process"),
          choices = stats::setNames(
            c("ar1", "ma1", "trend_stat", "rw", "rw_drift"),
            c(
              tr("AR(1) estacionário: yₜ = ρ₁yₜ₋₁ + eₜ", "Stationary AR(1): yₜ = ρ₁yₜ₋₁ + eₜ"),
              tr("MA(1) estacionário: yₜ = eₜ + α₁eₜ₋₁", "Stationary MA(1): yₜ = eₜ + α₁eₜ₋₁"),
              tr("Estacionário em tendência: yₜ = α₀t + uₜ", "Trend-stationary: yₜ = α₀t + uₜ"),
              tr("Passeio aleatório I(1): yₜ = yₜ₋₁ + eₜ", "Random walk I(1): yₜ = yₜ₋₁ + eₜ"),
              tr("Passeio aleatório com drift I(1)", "Random walk with drift I(1)")
            )
          ),
          selected = "ar1"
        ),
        shiny::conditionalPanel(
          condition = "input.tipo_proc == 'ar1' || input.tipo_proc == 'ma1' || input.tipo_proc == 'trend_stat'",
          ns = ns,
          shiny::sliderInput(
            ns("param_proc"), tr("Parâmetro (ρ₁ ou α₁)", "Parameter (ρ₁ or α₁)"),
            min = -0.90, max = 0.95, value = 0.75, step = 0.05
          )
        ),
        shiny::conditionalPanel(
          condition = "input.tipo_proc == 'rw_drift' || input.tipo_proc == 'trend_stat'",
          ns = ns,
          shiny::sliderInput(
            ns("drift"), tr("Inclinação / drift (α₀)", "Slope / drift (α₀)"),
            min = -0.30, max = 0.30, value = 0.12, step = 0.02
          )
        ),
        shiny::sliderInput(
          ns("adf_lags"), tr("Defasagens p no teste DF/ADF", "Lags p in DF/ADF test"),
          min = 0L, max = 4L, value = 1L, step = 1L
        ),
        shiny::checkboxInput(ns("diferenciar"), tr("Aplicar primeira diferença (Δyₜ)", "Apply first difference (Δyₜ)"), value = FALSE),
        shiny::checkboxInput(ns("adf_tend"), tr("Incluir tendência t no teste DF/ADF", "Include trend t in DF/ADF test"), value = FALSE)
      ),
      shiny::conditionalPanel(
        condition = "input.submodo == 'espuria'",
        ns = ns,
        shiny::sliderInput(
          ns("drift_esp"), tr("Drift comum nas séries I(1)", "Common drift in I(1) series"),
          min = 0.0, max = 0.25, value = 0.0, step = 0.05
        ),
        shiny::checkboxInput(
          ns("incluir_tend_esp"),
          tr("Controlar tendência linear t em nível (Y ~ X + t)", "Control linear trend t in levels (Y ~ X + t)"),
          value = FALSE
        )
      ),
      shiny::sliderInput(
        ns("n"), tr("Tamanho da série (n)", "Series length (n)"),
        min = 50L, max = 200L, value = 120L, step = 10L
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
      bslib::card_header(shiny::textOutput(ns("tit_g1"))),
      bslib::card_body(shiny::plotOutput(ns("grafico_1"), height = "270px"))
    ),
    bslib::card(
      bslib::card_header(shiny::textOutput(ns("tit_g2"))),
      bslib::card_body(shiny::plotOutput(ns("grafico_2"), height = "285px"))
    ),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(
          shiny::p(
            if (identical(idioma, "en")) {
              shiny::tagList(
                "Large-sample OLS inference in time series relies on weak dependence rather than random sampling. ",
                "In covariance-stationary processes I(0)—such as stable AR(1) with |ρ₁| < 1 (Corr(yₜ, yₜ₊ₕ) = ρ₁ʰ, eq. 11.4) or MA(1) ",
                "(cutoff after h = 1, eq. 11.1)—temporal correlation dies out fast enough for the Law of Large Numbers and Central Limit ",
                "Theorem to hold (Wooldridge, 2013, sec. 11.1; Yuksel & Aydede, n.d., sec. 28.6: PACF cutoff signals AR, ACF cutoff signals MA). ",
                "By contrast, an I(1) random walk accumulates every past shock, so Var(yₜ) = σₑ²t grows linearly with time (eq. 11.21). ",
                "Because a deterministic trend also inflates raw ρ̂₁ toward 1, Wooldridge (2013, sec. 11.3) compares raw ρ̂₁ against ",
                shiny::em("detrended"), " ρ̂₁ and includes t in the DF/ADF regression (eq. 18.25) to separate trend-stationary series from unit roots."
              )
            } else {
              shiny::tagList(
                "A inferência assintótica de MQO em séries temporais apoia-se em dependência fraca no lugar de amostragem aleatória. ",
                "Em processos estacionários em covariância I(0) — como o AR(1) estável com |ρ₁| < 1 (Corr(yₜ, yₜ₊ₕ) = ρ₁ʰ, eq. 11.4) ou o MA(1) ",
                "(corte após h = 1, eq. 11.1) — a correlação temporal dissipa-se rápido o bastante para sustentar a Lei dos Grandes Números e ",
                "o Teorema Central do Limite (Wooldridge, 2013, seção 11.1; Yuksel e Aydede, s.d., seção 28.6: corte na PACF sugere AR e corte na ACF sugere MA). ",
                "Por outro lado, um passeio aleatório I(1) acumula todos os choques passados, de modo que Var(yₜ) = σₑ²t cresce linearmente com t (eq. 11.21). ",
                "Uma vez que uma tendência determinística também empurra ρ̂₁ bruto para perto de 1, Wooldridge (2013, seção 11.3) compara ρ̂₁ bruto com ",
                "ρ̂₁ após ", shiny::em("detrending"), " e inclui t na regressão DF/ADF (eq. 18.25) para separar estacionariedade em tendência de raiz unitária."
              )
            }
          ),
          shiny::p(
            if (identical(idioma, "en")) {
              shiny::tagList(
                "Granger and Newbold (1974) and Davidson and MacKinnon (1993; cited by Wooldridge, 2013, sec. 18.3, p. 645) show that ",
                "regressing two independent I(1) random walks in levels rejects a true null at 5% in 66.2% of samples at n = 50 and 84.7% ",
                "at n = 250, while R² converges to a non-degenerate random variable. Unlike deterministic trends in Chapter 10, adding a ",
                "linear trend t to Y ~ X + t does not cure spurious regression between stochastic random walks; taking first differences ",
                "Δyₜ = yₜ − yₜ₋₁ turns both series into I(0) and restores the nominal 5% rejection rate."
              )
            } else {
              shiny::tagList(
                "Granger e Newbold (1974) e Davidson e MacKinnon (1993; citados por Wooldridge, 2013, seção 18.3, p. 645) demonstram que ",
                "regredir dois passeios aleatórios I(1) independentes em nível rejeita uma hipótese nula verdadeira a 5% em 66,2% das amostras ",
                "com n = 50 e em 84,7% com n = 250, enquanto o R² converge para uma variável aleatória não degenerada. Ao contrário das ",
                "tendências determinísticas do Capítulo 10, acrescentar t linear em Y ~ X + t não elimina a regressão espúria entre passeios ",
                "estocásticos; aplicar primeiras diferenças Δyₜ = yₜ − yₜ₋₁ converte as séries em I(0) e recompõe a taxa nominal de 5%."
              )
            }
          ),
          shiny::p(
            shiny::strong(tr("Experimente: ", "Try it: ")),
            tr(
              "escolha \"Estacionário em tendência\" com ρ₁ = 0,40 e veja ρ̂₁ bruto alto ao lado de ρ̂₁ sem tendência próximo de 0,40 — sem marcar \"Incluir tendência t no teste DF/ADF\", o teste confunde a reta com I(1), mas ao marcá-la rejeita a raiz unitária; depois vá ao experimento de regressão espúria e marque \"Controlar tendência linear t\" para verificar que só a primeira diferença (Δ) devolve a rejeição a ~5%.",
              "select \"Trend-stationary\" with ρ₁ = 0.40 and compare the high raw ρ̂₁ against detrended ρ̂₁ near 0.40—without checking \"Include trend t in DF/ADF test\", the test mistakes the trend for I(1), whereas checking it rejects the unit root; then open the spurious regression experiment and check \"Control linear trend t\" to verify that only first differencing (Δ) brings rejection back to ~5%."
            )
          )
        )
      ),
      cartao_cuidados(
        tr("Cuidados", "Watch out"),
        stats::setNames(
          list(
            tr(
              "Sob H₀: θ = 0 (ρ₁ = 1), t_θ̂ segue a distribuição assimétrica à esquerda de Dickey e Fuller (1979): a 5%, os críticos assintóticos são −2,86 sem tendência e −3,41 com tendência (Wooldridge, 2013, Tabelas 18.2 e 18.3), nunca −1,96.",
              "Under H₀: θ = 0 (ρ₁ = 1), t_θ̂ follows the left-skewed Dickey and Fuller (1979) distribution: 5% asymptotic critical values are −2.86 without trend and −3.41 with trend (Wooldridge, 2013, Tables 18.2 and 18.3), never −1.96."
            ),
            tr(
              "Não rejeitar I(1) no teste ADF não prova que ρ₁ = 1, dado o baixo poder contra raízes próximas de 1 em amostras moderadas; por isso, Yuksel e Aydede (s.d., seção 28.5) combinam o ADF com o teste KPSS de Kwiatkowski et al. (1992), cuja nula é estacionariedade.",
              "Failing to reject I(1) in the ADF test does not prove ρ₁ = 1, given its low power against near-unit roots in moderate samples; Yuksel and Aydede (n.d., sec. 28.5) therefore pair ADF with the KPSS test of Kwiatkowski et al. (1992), whose null is stationarity."
            )
          ),
          c(
            tr("Críticos de Dickey-Fuller", "Dickey-Fuller criticals"),
            tr("Poder do ADF e KPSS", "ADF power and KPSS")
          )
        )
      )
    )
  )
}

mod_estacionariedade_espuria_server <- function(id, modo) {
  shiny::moduleServer(id, function(input, output, session) {
    semente_atual <- shiny::reactiveVal(2043L)
    shiny::observeEvent(input$sortear, {
      semente_atual(semente_atual() + 1L)
    })

    base_z <- shiny::reactive({
      gerar_base_ts(250L, 1L, semente_atual())
    })

    base_esp <- shiny::reactive({
      gerar_base_espuria(220L, 400L, semente_atual() + 10L)
    })

    n_deb <- shiny::debounce(shiny::reactive(input$n), 180)
    drift_esp_deb <- shiny::debounce(shiny::reactive(input$drift_esp), 200)

    res_proc <- shiny::reactive({
      shiny::req(input$submodo == "processo", n_deb(), input$tipo_proc, is.finite(input$adf_lags))
      p_val <- if (input$tipo_proc %in% c("ar1", "ma1", "trend_stat")) {
        shiny::req(is.finite(input$param_proc))
        input$param_proc
      } else {
        0.75
      }
      dr_val <- if (input$tipo_proc %in% c("rw_drift", "trend_stat")) {
        shiny::req(is.finite(input$drift))
        input$drift
      } else {
        0.12
      }
      df <- simular_processo_ts(
        n = n_deb(),
        tipo = input$tipo_proc,
        param = p_val,
        drift = dr_val,
        base_z = base_z()
      )
      serie <- if (isTRUE(input$diferenciar)) diff(df$y) else df$y
      t_serie <- if (isTRUE(input$diferenciar)) df$t[-1L] else df$t
      acf_info <- calcular_acf_pacf(serie, lag_max = 16L)
      adf_info <- testar_adf(serie, lags = input$adf_lags, com_tendencia = isTRUE(input$adf_tend))
      list(
        df = data.frame(t = t_serie, y = serie),
        acf_info = acf_info,
        adf = adf_info
      )
    })

    res_esp <- shiny::reactive({
      shiny::req(input$submodo == "espuria", n_deb(), is.finite(drift_esp_deb()))
      simular_regressao_espuria(
        n = n_deb(),
        n_rep = 400L,
        drift_y = drift_esp_deb(),
        drift_x = drift_esp_deb(),
        incluir_tend = isTRUE(input$incluir_tend_esp),
        base_esp = base_esp()
      )
    })

    output$tit_vb1 <- shiny::renderText({
      if (input$submodo == "processo") tr("ρ̂₁ bruto / sem tend.", "Raw / detrended ρ̂₁")
      else tr("Rejeição a 5% (em nível)", "5% rejection (in levels)")
    })
    output$tit_vb2 <- shiny::renderText({
      if (input$submodo == "processo") {
        p_l <- if (is.finite(input$adf_lags)) as.integer(input$adf_lags) else 1L
        if (p_l == 0L) tr("Estatística DF (p = 0)", "DF statistic (p = 0)")
        else sprintf(tr("Estatística ADF (p = %d)", "ADF statistic (p = %d)"), p_l)
      } else {
        tr("Rejeição a 5% (em Δ)", "5% rejection (in Δ)")
      }
    })
    output$tit_vb3 <- shiny::renderText({
      if (input$submodo == "processo") tr("Crítico DF/ADF (5%)", "DF/ADF 5% critical")
      else tr("R² mediano (em nível)", "Median R² (in levels)")
    })
    output$tit_vb4 <- shiny::renderText({
      if (input$submodo == "processo") tr("Decisão DF/ADF (5%)", "DF/ADF decision (5%)")
      else tr("R² mediano (em Δ)", "Median R² (in Δ)")
    })

    output$vb1 <- shiny::renderText({
      if (input$submodo == "processo") {
        ac <- res_proc()$acf_info
        paste0(fmt_num(ac$rho1_bruto, 2), " / ", fmt_num(ac$rho1_det, 2))
      } else {
        fmt_pct(res_esp()$taxa_rejeicao_nivel, 1)
      }
    })
    output$vb2 <- shiny::renderText({
      if (input$submodo == "processo") fmt_num(res_proc()$adf$t_stat, 3)
      else fmt_pct(res_esp()$taxa_rejeicao_dif, 1)
    })
    output$vb3 <- shiny::renderText({
      if (input$submodo == "processo") fmt_num(res_proc()$adf$criticos[["5%"]], 2)
      else fmt_num(res_esp()$r2_mediano_nivel, 3)
    })
    output$vb4 <- shiny::renderText({
      if (input$submodo == "processo") {
        if (res_proc()$adf$rejeita_5) tr("Rejeita I(1)", "Rejects I(1)") else tr("Não rejeita I(1)", "Fails to reject I(1)")
      } else {
        fmt_num(res_esp()$r2_mediano_dif, 3)
      }
    })

    output$tit_g1 <- shiny::renderText({
      if (input$submodo == "processo") {
        if (isTRUE(input$diferenciar)) tr("Trajetória da série diferenciada (Δyₜ)", "Trajectory of differenced series (Δyₜ)")
        else tr("Trajetória da série simulada (yₜ)", "Trajectory of simulated series (yₜ)")
      } else {
        tr("Um par de passeios aleatórios I(1) independentes (Yₜ e Xₜ)", "A pair of independent I(1) random walks (Yₜ and Xₜ)")
      }
    })
    output$tit_g2 <- shiny::renderText({
      if (input$submodo == "processo") {
        tr("Correlograma: ACF e PACF com banda assintótica de 95% (±1,96/√n)", "Correlogram: ACF and PACF with 95% asymptotic band (±1.96/√n)")
      } else {
        tr("Distribuição de |t| em 400 pares independentes: nível vs. primeira diferença", "Distribution of |t| across 400 independent pairs: levels vs. first differences")
      }
    })

    output$grafico_1 <- shiny::renderPlot({
      pal <- paleta_modo(modo())
      if (input$submodo == "processo") {
        df <- res_proc()$df
        ggplot2::ggplot(df, ggplot2::aes(x = t, y = y)) +
          ggplot2::geom_hline(yintercept = 0, linetype = "dashed", colour = pal$neutro) +
          ggplot2::geom_line(colour = pal$destaque, linewidth = 0.85) +
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          ggplot2::labs(
            x = tr("Tempo (t)", "Time (t)"),
            y = if (isTRUE(input$diferenciar)) expression(Delta * y[t]) else expression(y[t])
          ) +
          tema_grafico(modo())
      } else {
        r <- res_esp()
        df_par <- data.frame(
          t = rep(seq_along(r$y_ex), 2L),
          valor = c(r$y_ex, r$x_ex),
          serie = factor(
            rep(c("Y", "X"), each = length(r$y_ex)),
            levels = c("Y", "X"),
            labels = c(tr("Passeio aleatório Y", "Random walk Y"),
                       tr("Passeio aleatório X (independente)", "Random walk X (independent)"))
          )
        )
        ggplot2::ggplot(df_par, ggplot2::aes(x = t, y = valor, colour = serie)) +
          ggplot2::geom_line(linewidth = 0.85) +
          ggplot2::scale_colour_manual(values = c(pal$destaque, pal$referencia)) +
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          ggplot2::labs(x = tr("Tempo (t)", "Time (t)"), y = tr("Nível", "Level"), colour = NULL) +
          tema_grafico(modo()) +
          ggplot2::theme(legend.position = "top")
      }
    }, bg = "transparent", alt = shiny::reactive({
      if (input$submodo == "processo") {
        tr("Gráfico de linha da trajetória temporal simulada.", "Line chart of the simulated time series trajectory.")
      } else {
        tr("Gráfico de linhas de dois passeios aleatórios independentes.", "Line chart of two independent random walks.")
      }
    }))

    output$grafico_2 <- shiny::renderPlot({
      pal <- paleta_modo(modo())
      if (input$submodo == "processo") {
        df_ap <- res_proc()$acf_info$df
        ic <- df_ap$ic[1L]
        df_long <- data.frame(
          lag = rep(df_ap$lag, 2L),
          valor = c(df_ap$acf, df_ap$pacf),
          tipo = factor(
            rep(c("ACF", "PACF"), each = nrow(df_ap)),
            levels = c("ACF", "PACF")
          )
        )
        ggplot2::ggplot(df_long, ggplot2::aes(x = lag, y = valor)) +
          ggplot2::geom_hline(yintercept = c(-ic, ic), linetype = "dashed", colour = pal$referencia, linewidth = 0.65) +
          ggplot2::geom_hline(yintercept = 0, colour = pal$neutro) +
          ggplot2::geom_col(fill = pal$destaque, width = 0.45) +
          ggplot2::facet_wrap(~ tipo, ncol = 2L) +
          ggplot2::scale_x_continuous(breaks = seq(2L, max(df_ap$lag), by = 2L)) +
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          ggplot2::coord_cartesian(ylim = c(-1, 1)) +
          ggplot2::labs(x = tr("Defasagem (h)", "Lag (h)"), y = tr("Correlação", "Correlation")) +
          tema_grafico(modo()) +
          ggplot2::theme(strip.text = ggplot2::element_text(colour = pal$texto, face = "bold"))
      } else {
        r <- res_esp()
        df_res <- r$df
        rot_niv <- if (isTRUE(input$incluir_tend_esp)) {
          tr("Em nível com tendência (Y ~ X + t)", "In levels with trend (Y ~ X + t)")
        } else {
          tr("Em nível (Y ~ X)", "In levels (Y ~ X)")
        }
        rot_dif <- tr("Em primeira diferença (ΔY ~ ΔX)", "In first differences (ΔY ~ ΔX)")
        df_res$regime_lbl <- factor(
          df_res$regime,
          levels = c("nivel", "diferenca"),
          labels = c(rot_niv, rot_dif)
        )
        df_crit <- data.frame(
          regime_lbl = factor(c(rot_niv, rot_dif), levels = c(rot_niv, rot_dif)),
          t_crit = c(r$t_crit_nivel, r$t_crit_dif)
        )
        ggplot2::ggplot(df_res, ggplot2::aes(x = abs_t, fill = regime_lbl)) +
          ggplot2::geom_histogram(bins = 26L, alpha = 0.80, position = "identity") +
          ggplot2::geom_vline(
            data = df_crit, ggplot2::aes(xintercept = t_crit),
            linetype = "dashed", colour = pal$linha, linewidth = 0.85
          ) +
          ggplot2::scale_fill_manual(values = c(pal$destaque, pal$referencia)) +
          ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
          ggplot2::facet_wrap(~ regime_lbl, ncol = 2L, scales = "free") +
          ggplot2::labs(
            subtitle = sprintf(
              tr("Linha tracejada: crítico t bilateral a 5%% (%s) — escalas horizontais livres por painel", "Dashed line: two-sided 5%% t critical (%s) — free horizontal scale per panel"),
              fmt_num(r$t_crit_nivel, 2)
            ),
            x = tr("Estatística |t| da inclinação", "Slope |t| statistic"),
            y = tr("Pares simulados", "Simulated pairs"),
            fill = NULL
          ) +
          tema_grafico(modo()) +
          ggplot2::theme(
            legend.position = "none",
            strip.text = ggplot2::element_text(colour = pal$texto, face = "bold")
          )
      }
    }, bg = "transparent", alt = shiny::reactive({
      if (input$submodo == "processo") {
        tr("Painéis lado a lado com as funções ACF e PACF.", "Side-by-side panels showing ACF and PACF functions.")
      } else {
        tr("Histogramas comparando |t| em nível versus primeiras diferenças em 400 pares de passeios aleatórios independentes.", "Histograms comparing |t| in levels versus first differences across 400 pairs of independent random walks.")
      }
    }))
  })
}
