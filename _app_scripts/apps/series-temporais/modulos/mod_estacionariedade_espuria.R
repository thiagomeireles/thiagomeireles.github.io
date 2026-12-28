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
            tr("Processos, ACF/PACF e ADF", "Processes, ACF/PACF & ADF"),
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
            c("ar1", "ma1", "rw", "rw_drift"),
            c(
              tr("AR(1) estacionário: yₜ = ρ₁yₜ₋₁ + eₜ", "Stationary AR(1): yₜ = ρ₁yₜ₋₁ + eₜ"),
              tr("MA(1) estacionário: yₜ = eₜ + α₁eₜ₋₁", "Stationary MA(1): yₜ = eₜ + α₁eₜ₋₁"),
              tr("Passeio aleatório I(1): yₜ = yₜ₋₁ + eₜ", "Random walk I(1): yₜ = yₜ₋₁ + eₜ"),
              tr("Passeio aleatório com drift", "Random walk with drift")
            )
          ),
          selected = "ar1"
        ),
        shiny::conditionalPanel(
          condition = "input.tipo_proc == 'ar1' || input.tipo_proc == 'ma1'",
          ns = ns,
          shiny::sliderInput(
            ns("param_proc"), tr("Parâmetro (ρ₁ ou α₁)", "Parameter (ρ₁ or α₁)"),
            min = -0.90, max = 0.95, value = 0.75, step = 0.05
          )
        ),
        shiny::conditionalPanel(
          condition = "input.tipo_proc == 'rw_drift'",
          ns = ns,
          shiny::sliderInput(
            ns("drift"), tr("Drift (α₀)", "Drift (α₀)"),
            min = -0.30, max = 0.30, value = 0.12, step = 0.02
          )
        ),
        shiny::checkboxInput(ns("diferenciar"), tr("Aplicar primeira diferença (Δyₜ)", "Apply first difference (Δyₜ)"), value = FALSE),
        shiny::checkboxInput(ns("adf_tend"), tr("Incluir tendência no teste ADF", "Include trend in ADF test"), value = FALSE)
      ),
      shiny::conditionalPanel(
        condition = "input.submodo == 'espuria'",
        ns = ns,
        shiny::sliderInput(
          ns("drift_esp"), tr("Drift comum nas séries I(1)", "Common drift in I(1) series"),
          min = 0.0, max = 0.25, value = 0.0, step = 0.05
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
      bslib::card_body(shiny::plotOutput(ns("grafico_2"), height = "270px"))
    ),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(
          shiny::p(tr(
            "Processos fracamente dependentes — como AR(1) com |ρ₁| < 1 ou MA(1) — têm autocorrelação que decai para zero com a distância temporal h, permitindo a Lei dos Grandes Números e o Teorema Central do Limite (Wooldridge, seção 11.1). Já um passeio aleatório I(1) acumula todos os choques passados: sua variância cresce com t e sua ACF permanece perto de 1 por muitas defasagens.",
            "Weakly dependent processes—such as AR(1) with |ρ₁| < 1 or MA(1)—have autocorrelation decaying to zero with horizon h, enabling the Law of Large Numbers and Central Limit Theorem (Wooldridge, sec. 11.1). By contrast, an I(1) random walk accumulates every past shock: its variance grows with t and its ACF stays close to 1 across many lags."
          )),
          shiny::p(tr(
            "Regredir duas séries I(1) independentes em nível gera o problema da regressão espúria (Granger e Newbold, 1974; Wooldridge, seção 18.3): as estatísticas |t| divergem com n e o R² não converge a zero. Tomar a primeira diferença Δyₜ = yₜ − yₜ₋₁ transforma I(1) em I(0) e restaura a taxa nominal de rejeição de 5%.",
            "Regressing two independent I(1) series in levels creates the spurious regression problem (Granger & Newbold, 1974; Wooldridge, sec. 18.3): |t| statistics diverge with n and R² fails to converge to zero. Taking first differences Δyₜ = yₜ − yₜ₋₁ turns I(1) into I(0) and restores the nominal 5% rejection rate."
          )),
          shiny::p(shiny::strong(tr("Experimente: ", "Try it: ")), tr(
            "compare o passeio aleatório antes e depois de marcar \"Aplicar primeira diferença (Δyₜ)\" na ACF/PACF e no teste ADF; depois passe para o experimento de regressão espúria para ver quantas vezes duas séries independentes parecem significativas a 5%.",
            "compare the random walk before and after checking \"Apply first difference (Δyₜ)\" in the ACF/PACF and ADF test; then switch to the spurious regression experiment to see how often two independent series look significant at 5%."
          ))
        )
      ),
      cartao_cuidados(
        tr("Cuidados", "Watch out"),
        stats::setNames(
          list(
            tr(
              "Nunca use os valores críticos da normal padrão (−1,96) no teste DF/ADF: sob raiz unitária, a distribuição é assimétrica à esquerda (Wooldridge, Tabelas 18.2 e 18.3).",
              "Never use standard normal critical values (−1.96) in the DF/ADF test: under a unit root, the null distribution is skewed left (Wooldridge, Tables 18.2 and 18.3)."
            ),
            tr(
              "Não rejeitar H₀ no teste ADF significa falta de evidência contra raiz unitária — não prova que ρ₁ = 1, pois o teste tem baixo poder contra alternativas próximas de 1 (como 0,9).",
              "Failing to reject H₀ in the ADF test means insufficient evidence against a unit root—it does not prove ρ₁ = 1, as the test has low power against near-unit alternatives (like 0.9)."
            )
          ),
          c(
            tr("Críticos de Dickey-Fuller", "Dickey-Fuller criticals"),
            tr("Poder do teste ADF", "ADF test power")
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
      gerar_base_ts(220L, 1L, semente_atual())
    })

    n_deb <- shiny::debounce(shiny::reactive(input$n), 200)
    drift_esp_deb <- shiny::debounce(shiny::reactive(input$drift_esp), 250)

    res_proc <- shiny::reactive({
      shiny::req(input$submodo == "processo", n_deb(), input$tipo_proc)
      p_val <- if (input$tipo_proc %in% c("ar1", "ma1")) {
        shiny::req(is.finite(input$param_proc))
        input$param_proc
      } else {
        0.75
      }
      dr_val <- if (input$tipo_proc == "rw_drift") {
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
      adf_info <- testar_adf(serie, lags = 1L, com_tendencia = isTRUE(input$adf_tend))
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
        n_rep = 200L,
        drift_y = drift_esp_deb(),
        drift_x = drift_esp_deb(),
        semente = semente_atual() + 10L
      )
    })

    output$tit_vb1 <- shiny::renderText({
      if (input$submodo == "processo") tr("Autocorrelação ρ̂₁", "Autocorrelation ρ̂₁")
      else tr("Rejeição a 5% (em nível)", "5% rejection (in levels)")
    })
    output$tit_vb2 <- shiny::renderText({
      if (input$submodo == "processo") tr("Estatística ADF (t)", "ADF statistic (t)")
      else tr("Rejeição a 5% (em Δ)", "5% rejection (in Δ)")
    })
    output$tit_vb3 <- shiny::renderText({
      if (input$submodo == "processo") tr("Crítico ADF (5%)", "ADF 5% critical")
      else tr("R² mediano (em nível)", "Median R² (in levels)")
    })
    output$tit_vb4 <- shiny::renderText({
      if (input$submodo == "processo") tr("Decisão ADF (5%)", "ADF decision (5%)")
      else tr("R² mediano (em Δ)", "Median R² (in Δ)")
    })

    output$vb1 <- shiny::renderText({
      if (input$submodo == "processo") fmt_num(res_proc()$acf_info$rho1_bruto, 3)
      else fmt_pct(res_esp()$taxa_rejeicao_nivel, 1)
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
        tr("Um par de passeios aleatórios independentes (Yₜ e Xₜ)", "A pair of independent random walks (Yₜ and Xₜ)")
      }
    })
    output$tit_g2 <- shiny::renderText({
      if (input$submodo == "processo") {
        tr("Correlograma: ACF e PACF com banda de 95% (±1,96/√n)", "Correlogram: ACF and PACF with 95% band (±1.96/√n)")
      } else {
        tr("Distribuição de |t| em 200 pares independentes: nível vs. diferença", "Distribution of |t| across 200 independent pairs: levels vs. differences")
      }
    })

    output$grafico_1 <- shiny::renderPlot({
      pal <- paleta_modo(modo())
      if (input$submodo == "processo") {
        df <- res_proc()$df
        ggplot2::ggplot(df, ggplot2::aes(x = t, y = y)) +
          ggplot2::geom_hline(yintercept = 0, linetype = "dashed", colour = pal$neutro) +
          ggplot2::geom_line(colour = pal$destaque, linewidth = 0.85) +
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
          ggplot2::labs(x = tr("Tempo (t)", "Time (t)"), y = tr("Nível", "Level"), colour = NULL) +
          tema_grafico(modo()) +
          ggplot2::theme(legend.position = "top")
      }
    }, alt = shiny::reactive({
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
          ggplot2::geom_hline(yintercept = c(-ic, ic), linetype = "dashed", colour = pal$referencia, linewidth = 0.6) +
          ggplot2::geom_hline(yintercept = 0, colour = pal$neutro) +
          ggplot2::geom_col(fill = pal$destaque, width = 0.45) +
          ggplot2::facet_wrap(~ tipo, ncol = 2L) +
          ggplot2::scale_x_continuous(breaks = seq(2L, max(df_ap$lag), by = 2L)) +
          ggplot2::coord_cartesian(ylim = c(-1, 1)) +
          ggplot2::labs(x = tr("Defasagem (h)", "Lag (h)"), y = tr("Correlação", "Correlation")) +
          tema_grafico(modo()) +
          ggplot2::theme(strip.text = ggplot2::element_text(colour = pal$texto))
      } else {
        df_res <- res_esp()$df
        df_res$regime_lbl <- factor(
          df_res$regime,
          levels = c("nivel", "diferenca"),
          labels = c(tr("Em nível (Y ~ X)", "In levels (Y ~ X)"),
                     tr("Em diferença (ΔY ~ ΔX)", "In differences (ΔY ~ ΔX)"))
        )
        ggplot2::ggplot(df_res, ggplot2::aes(x = abs_t, fill = regime_lbl)) +
          ggplot2::geom_histogram(bins = 28L, alpha = 0.78, position = "identity") +
          ggplot2::geom_vline(xintercept = 1.96, linetype = "dashed", colour = pal$linha, linewidth = 0.8) +
          ggplot2::scale_fill_manual(values = c(pal$destaque, pal$referencia)) +
          ggplot2::facet_wrap(~ regime_lbl, ncol = 2L, scales = "free_y") +
          ggplot2::labs(
            x = tr("|t| estimado (linha tracejada: 1,96)", "Estimated |t| (dashed line: 1.96)"),
            y = tr("Contagem", "Count"),
            fill = NULL
          ) +
          tema_grafico(modo()) +
          ggplot2::theme(
            legend.position = "none",
            strip.text = ggplot2::element_text(colour = pal$texto)
          )
      }
    }, alt = shiny::reactive({
      if (input$submodo == "processo") {
        tr("Painéis lado a lado com as funções ACF e PACF.", "Side-by-side panels showing ACF and PACF functions.")
      } else {
        tr("Histogramas comparando |t| em nível versus primeiras diferenças na regressão espúria.", "Histograms comparing |t| in levels versus first differences in spurious regression.")
      }
    }))
  })
}
