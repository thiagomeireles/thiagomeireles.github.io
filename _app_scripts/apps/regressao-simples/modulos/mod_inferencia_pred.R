# =============================================================================
# Script:  mod_inferencia_pred.R (Aba 2: Inferência, ANOVA, predição e Scheffé)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-17
#
# Entrada:
#   - Dados sincronizados da Aba 1, exemplos dos livros (Prob. 16.25 de calibração,
#     Fig. 11.3.3 de bandas simultâneas) ou simulação normal; nível α, hipótese
#     geral H0: beta = beta0, ponto alvo X = z e número m de pontos de Bonferroni
# Saída:
#   - Value boxes, gráficos (IC da média vs. IP individual, bandas simultâneas de
#     Scheffé vs. Bonferroni ou curva t(n - 2)), tabelas de coeficientes, ANOVA
#     da regressão e intervalos em X = z, e cartões Entenda e Cuidados
# =============================================================================

mod_inferencia_pred_ui <- function(id) {
  ns <- shiny::NS(id)
  pr_lista <- presets_inferencia()
  escolhas_pr <- stats::setNames(names(pr_lista), purrr::map_chr(pr_lista, "rotulo"))

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 345,
      shiny::selectInput(
        ns("fonte_inf"),
        tr("Conjunto de dados", "Dataset"),
        choices = escolhas_pr,
        selected = "aba1"
      ),
      shiny::uiOutput(ns("nota_preset_inf")),
      shiny::conditionalPanel(
        condition = "input.fonte_inf == 'sim_inferencia'",
        ns = ns,
        shiny::sliderInput(
          ns("n_inf"),
          tr("Tamanho da amostra (n)", "Sample size (n)"),
          min = 10, max = 200, value = 35, step = 5
        ),
        shiny::sliderInput(
          ns("se_inf"),
          tr("Desvio padrão do erro (σₑ)", "Error standard deviation (σₑ)"),
          min = 0.5, max = 12, value = 4.0, step = 0.5
        ),
        shiny::actionButton(
          ns("sortear_inf"),
          tr("Sortear nova amostra", "Draw new sample"),
          class = "btn-sm btn-primary mb-2"
        )
      ),
      shiny::sliderInput(
        ns("alpha_inf"),
        tr("Nível de significância (α)", "Significance level (α)"),
        min = 0.01, max = 0.15, value = 0.05, step = 0.01
      ),
      shiny::numericInput(
        ns("beta0_inf"),
        tr("Valor sob H₀ para a inclinação (H₀: β = β₀)", "Null slope value (H₀: β = β₀)"),
        value = 0, step = 0.1
      ),
      shiny::sliderInput(
        ns("z_pred"),
        tr("Ponto alvo X = z para estimação e predição", "Target point X = z for estimation and prediction"),
        min = 13, max = 47, value = 28, step = 0.5
      ),
      shiny::radioButtons(
        ns("vis_inf"),
        tr("Visualização", "Plot view"),
        choices = stats::setNames(
          c("ic_ip", "scheffe_bonf", "curva_t"),
          c(
            tr("IC da média E(Y | z) vs. predição individual", "Mean CI E(Y | z) vs. individual prediction"),
            tr("Bandas simultâneas (Scheffé vs. Bonferroni)", "Simultaneous bands (Scheffé vs. Bonferroni)"),
            tr("Distribuição t(n − 2) para H₀: β = β₀", "t(n − 2) distribution for H₀: β = β₀")
          )
        ),
        selected = "ic_ip"
      ),
      shiny::conditionalPanel(
        condition = "input.vis_inf == 'scheffe_bonf'",
        ns = ns,
        shiny::sliderInput(
          ns("m_bonf"),
          tr("Pontos simultâneos em Bonferroni (m)", "Simultaneous Bonferroni points (m)"),
          min = 1, max = 12, value = 3, step = 1
        )
      )
    ),
    bslib::layout_columns(
      fill = FALSE,
      bslib::value_box(
        title = tr("Inclinação β̂ e teste de hipótese", "Slope β̂ and hypothesis test"),
        value = shiny::textOutput(ns("vb_beta_inf")),
        shiny::textOutput(ns("vb_beta_inf_sub")),
        theme = "primary"
      ),
      bslib::value_box(
        title = shiny::textOutput(ns("vb_media_z_titulo")),
        value = shiny::textOutput(ns("vb_media_z")),
        shiny::textOutput(ns("vb_media_z_sub")),
        theme = "info"
      ),
      bslib::value_box(
        title = shiny::textOutput(ns("vb_pred_z_titulo")),
        value = shiny::textOutput(ns("vb_pred_z")),
        shiny::textOutput(ns("vb_pred_z_sub")),
        theme = NULL
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(shiny::textOutput(ns("titulo_graf_inf"))),
        bslib::card_body(shiny::plotOutput(ns("grafico_inf"), height = "395px"))
      ),
      bslib::card(
        bslib::card_header(tr("Coeficientes, ANOVA e intervalos em X = z", "Coefficients, ANOVA and intervals at X = z")),
        bslib::card_body(
          shiny::uiOutput(ns("tabela_coefs_inf")),
          shiny::hr(),
          shiny::uiOutput(ns("tabela_anova_inf")),
          shiny::hr(),
          shiny::uiOutput(ns("tabela_bandas_z"))
        )
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(texto_inferencia_reg())
      ),
      cartao_cuidados(tr("Cuidados", "Watch out"), cuidados_inferencia_reg())
    )
  )
}

configurar_slider_z <- function(df_x, z_padrao = NULL) {
  x_min <- min(df_x)
  x_max <- max(df_x)
  amp <- max(x_max - x_min, 1)
  passo <- signif(amp / 120, 1)
  lo <- floor((x_min - 0.35 * amp) / passo) * passo
  hi <- ceiling((x_max + 0.35 * amp) / passo) * passo
  z0 <- if (!is.null(z_padrao) && is.finite(z_padrao) && z_padrao >= lo && z_padrao <= hi) {
    round(z_padrao / passo) * passo
  } else {
    round(mean(df_x) / passo) * passo
  }
  list(min = lo, max = hi, value = z0, step = passo)
}

mod_inferencia_pred_server <- function(id, modo, reg_reativa) {
  shiny::moduleServer(id, function(input, output, session) {
    base_z_inf <- shiny::reactiveVal(gerar_base_reg())

    shiny::observeEvent(input$sortear_inf, {
      base_z_inf(gerar_base_reg())
    }, ignoreInit = TRUE)

    n_inf_d <- shiny::reactive(input$n_inf) |> shiny::debounce(200)
    se_inf_d <- shiny::reactive(input$se_inf) |> shiny::debounce(200)
    alpha_d <- shiny::reactive(input$alpha_inf) |> shiny::debounce(150)
    beta0_d <- shiny::reactive(input$beta0_inf) |> shiny::debounce(200)
    z_pred_d <- shiny::reactive(input$z_pred) |> shiny::debounce(150)
    m_bonf_d <- shiny::reactive(input$m_bonf) |> shiny::debounce(150)

    dados_base_inf <- shiny::reactive({
      shiny::req(input$fonte_inf)
      pr <- presets_inferencia()[[input$fonte_inf]]
      shiny::req(!is.null(pr))

      if (isTRUE(pr$usa_aba1)) {
        reg1 <- reg_reativa()
        shiny::req(!is.null(reg1))
        z_sug <- if (abs(reg1$x_bar - 30) < 1e-6 && reg1$n == 20L) 28 else round(mean(reg1$df$x), 2)
        list(
          df = reg1$df[, c("x", "y"), drop = FALSE],
          curto = reg1$rotulo_curto,
          eixo_x = reg1$eixo_x,
          eixo_y = reg1$eixo_y,
          digitos = reg1$digitos,
          z_padrao = z_sug,
          chave = paste0("aba1:", reg1$rotulo_curto)
        )
      } else if (isTRUE(pr$simulado)) {
        shiny::req(is.finite(n_inf_d()), is.finite(se_inf_d()))
        df_s <- montar_df_simulado_reg(
          base_z = base_z_inf(),
          n = n_inf_d(),
          beta0 = 10,
          beta1 = 1.8,
          sigma_e = se_inf_d(),
          cenario = "linear"
        )
        list(
          df = df_s,
          curto = sprintf(tr("Simulação normal (n = %d, σₑ = %s)", "Normal simulation (n = %d, σₑ = %s)"), as.integer(n_inf_d()), fmt_num(se_inf_d(), 1)),
          eixo_x = pr$eixo_x,
          eixo_y = pr$eixo_y,
          digitos = pr$digitos,
          z_padrao = pr$z_padrao,
          chave = "sim_inferencia"
        )
      } else {
        list(
          df = pr$df,
          curto = pr$curto,
          eixo_x = pr$eixo_x,
          eixo_y = pr$eixo_y,
          digitos = pr$digitos,
          z_padrao = pr$z_padrao,
          chave = input$fonte_inf
        )
      }
    })

    shiny::observeEvent(input$fonte_inf, {
      pr <- presets_inferencia()[[input$fonte_inf]]
      shiny::req(!is.null(pr))
      if (is.finite(pr$alpha)) {
        shiny::updateSliderInput(session, "alpha_inf", value = pr$alpha)
      }
      if (is.finite(pr$beta0_h0)) {
        shiny::updateNumericInput(session, "beta0_inf", value = pr$beta0_h0)
      }
      if (!is.null(pr$m_bonf)) {
        shiny::updateSliderInput(session, "m_bonf", value = pr$m_bonf)
      }
      if (identical(input$fonte_inf, "cb_11_3_bandas")) {
        shiny::updateRadioButtons(session, "vis_inf", selected = "scheffe_bonf")
      }
    }, ignoreInit = TRUE)

    shiny::observeEvent(dados_base_inf()$chave, {
      db <- dados_base_inf()
      cfg_z <- configurar_slider_z(db$df$x, db$z_padrao)
      shiny::updateSliderInput(session, "z_pred", min = cfg_z$min, max = cfg_z$max, value = cfg_z$value, step = cfg_z$step)
    }, ignoreInit = TRUE)

    reg_inf <- shiny::reactive({
      db <- dados_base_inf()
      shiny::req(is.finite(alpha_d()))
      b0_val <- beta0_d()
      shiny::validate(shiny::need(
        !is.null(b0_val) && length(b0_val) == 1L && is.finite(b0_val),
        tr("Informe um valor numérico finito para β₀ sob H₀.", "Enter a finite numeric value for the null slope β₀.")
      ))
      calcular_mqo_completo(
        df = db$df,
        alpha = alpha_d(),
        beta0_h0 = b0_val,
        rotulo_curto = db$curto,
        eixo_x = db$eixo_x,
        eixo_y = db$eixo_y,
        digitos = db$digitos
      )
    })

    faixas_inf <- shiny::reactive({
      reg <- reg_inf()
      db <- dados_base_inf()
      cfg_z <- configurar_slider_z(db$df$x, db$z_padrao)
      z_in <- z_pred_d()
      z_uso <- if (is.finite(z_in) && z_in >= cfg_z$min - 1e-6 && z_in <= cfg_z$max + 1e-6) {
        z_in
      } else {
        cfg_z$value
      }
      m_uso <- if (is.finite(m_bonf_d())) m_bonf_d() else 3L
      calcular_faixas_inferencia(reg, z_pred = z_uso, alpha = reg$alpha, m_bonf = m_uso)
    })

    output$nota_preset_inf <- shiny::renderUI({
      pr <- presets_inferencia()[[input$fonte_inf]]
      shiny::req(!is.null(pr))
      shiny::p(class = "small text-muted mb-2", pr$nota)
    })

    output$vb_beta_inf <- shiny::renderText({
      reg <- reg_inf()
      sprintf("β̂ = %s (EP = %s)", fmt_num(reg$beta_hat, reg$digitos), fmt_num(reg$ep_beta, max(reg$digitos, 3L)))
    })

    output$vb_beta_inf_sub <- shiny::renderText({
      reg <- reg_inf()
      sprintf_p(
        tr("IC %s: %s | t(β₀ = %s) = %s (valor-p = %s)", "%s CI: %s | t(β₀ = %s) = %s (p-value = %s)"),
        fmt_pct(1 - reg$alpha, 0),
        fmt_ic(reg$ic_beta[1L], reg$ic_beta[2L], reg$digitos),
        fmt_num(reg$beta0_h0, 2),
        fmt_num(reg$t_beta_h0, 2),
        fmt_p_app(reg$p_beta_h0)
      )
    })

    output$vb_media_z_titulo <- shiny::renderText({
      fx <- faixas_inf()
      sprintf(tr("Média esperada E(Y | X = %s)", "Expected mean E(Y | X = %s)"), fmt_num(fx$z_pred, 2))
    })

    output$vb_media_z <- shiny::renderText({
      reg <- reg_inf()
      fx <- faixas_inf()
      sprintf("ŷ(z) = %s", fmt_num(fx$y_hat_z, reg$digitos))
    })

    output$vb_media_z_sub <- shiny::renderText({
      reg <- reg_inf()
      fx <- faixas_inf()
      sprintf(
        tr("IC %s pontual: %s | Scheffé: %s", "Pointwise %s CI: %s | Scheffé: %s"),
        fmt_pct(1 - reg$alpha, 0),
        fmt_ic(fx$ic_z[1L], fx$ic_z[2L], reg$digitos),
        fmt_ic(fx$scheffe_z[1L], fx$scheffe_z[2L], reg$digitos)
      )
    })

    output$vb_pred_z_titulo <- shiny::renderText({
      fx <- faixas_inf()
      sprintf(tr("Predição individual Y₀ em X = %s", "Individual prediction Y₀ at X = %s"), fmt_num(fx$z_pred, 2))
    })

    output$vb_pred_z <- shiny::renderText({
      reg <- reg_inf()
      fx <- faixas_inf()
      fmt_ic(fx$ip_z[1L], fx$ip_z[2L], reg$digitos)
    })

    output$vb_pred_z_sub <- shiny::renderText({
      fx <- faixas_inf()
      razao <- fx$ep_pred_z / pmax(fx$ep_media_z, 1e-12)
      base_t <- sprintf(
        tr("Largura IP / IC = %sx (EP pred. = %s)", "PI / CI width = %sx (pred. SE = %s)"),
        fmt_num(razao, 2), fmt_num(fx$ep_pred_z, 2)
      )
      if (fx$extrapolado) {
        paste0(base_t, tr(" | Extrapolação fora de [mín X; máx X]!", " | Extrapolation outside [min X, max X]!"))
      } else {
        base_t
      }
    })

    output$titulo_graf_inf <- shiny::renderText({
      vis <- input$vis_inf
      reg <- reg_inf()
      conf_txt <- fmt_pct(1 - reg$alpha, 0)
      if (identical(vis, "scheffe_bonf")) {
        sprintf(
          tr("Bandas de %s: pontual t vs. Bonferroni (m = %d) vs. Scheffé", "%s bands: pointwise t vs. Bonferroni (m = %d) vs. Scheffé"),
          conf_txt, faixas_inf()$m_bonf
        )
      } else if (identical(vis, "curva_t")) {
        tr("Distribuição t(n − 2) sob H₀: β = β₀ e regiões críticas bilaterais", "Null t(n − 2) distribution under H₀: β = β₀ and two-sided tails")
      } else {
        sprintf(
          tr("Faixa de confiança (%s) para a média vs. intervalo de predição", "Confidence band (%s) for the mean vs. prediction interval"),
          conf_txt
        )
      }
    })

    output$grafico_inf <- shiny::renderPlot({
      reg <- reg_inf()
      fx <- faixas_inf()
      p <- paleta_modo(modo())
      vis <- input$vis_inf

      if (identical(vis, "curva_t")) {
        t_obs <- reg$t_beta_h0
        x_lim <- max(4, reg$t_crit * 1.45, min(abs(t_obs) * 1.18, 12))
        xs <- seq(-x_lim, x_lim, length.out = 500L)
        df_t <- data.frame(x = xs, dens = stats::dt(xs, df = reg$gl_res))
        df_esq <- df_t[df_t$x <= -reg$t_crit, , drop = FALSE]
        df_dir <- df_t[df_t$x >= reg$t_crit, , drop = FALSE]
        t_plot <- max(-x_lim * 0.985, min(t_obs, x_lim * 0.985))

        ggplot2::ggplot(df_t, ggplot2::aes(x = x, y = dens)) +
          ggplot2::geom_area(data = df_esq, fill = p$referencia, alpha = 0.32) +
          ggplot2::geom_area(data = df_dir, fill = p$referencia, alpha = 0.32) +
          ggplot2::geom_line(colour = p$linha, linewidth = 0.95) +
          ggplot2::geom_vline(xintercept = c(-reg$t_crit, reg$t_crit), colour = p$referencia, linetype = "dashed", linewidth = 0.9) +
          ggplot2::geom_vline(xintercept = t_plot, colour = p$destaque, linewidth = 1.2) +
          ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          ggplot2::labs(
            title = sprintf_p(
              tr("t obs. = %s | t crít. = ±%s | valor-p = %s", "Observed t = %s | t crit. = ±%s | p-value = %s"),
              fmt_num(t_obs, 2), fmt_num(reg$t_crit, 3), fmt_p_app(reg$p_beta_h0)
            ),
            subtitle = if (abs(t_obs) > x_lim * 0.985) {
              tr("Linha encostada na borda: |t| observado excede a janela exibida", "Edge line: observed |t| exceeds the displayed axis window")
            } else {
              sprintf(
                tr("Para H0: inclinação = 0, F = t² = %s (gl = 1 e %d)", "For H0: slope = 0, F = t² = %s (df = 1 and %d)"),
                fmt_num(reg$f_val, 2), reg$gl_res
              )
            },
            x = sprintf("t(%d)", reg$gl_res),
            y = tr("Densidade", "Density"),
            caption = com_cores(
              tr(
                "Linha cheia {destaque_f}: t observado. Tracejados e áreas {referencia_pl}: região crítica bilateral.",
                "Solid {destaque} line: observed t. {Referencia} dashed lines and areas: two-sided critical region."
              ),
              modo()
            )
          ) +
          tema_grafico(modo())
      } else if (identical(vis, "scheffe_bonf")) {
        df_f <- fx$faixas
        cruz_txt <- if (is.finite(fx$m_cruzamento)) {
          sprintf(
            tr("Multiplicadores: t = %s | Bonferroni (m = %d) = %s | Scheffé = %s (cruza em m = %d)", "Multipliers: t = %s | Bonferroni (m = %d) = %s | Scheffé = %s (crosses at m = %d)"),
            fmt_num(fx$t_pont, 3), fx$m_bonf, fmt_num(fx$t_bonf, 3), fmt_num(fx$m_scheffe, 3), fx$m_cruzamento
          )
        } else {
          sprintf(
            tr("Multiplicadores: t = %s | Bonferroni (m = %d) = %s | Scheffé = %s", "Multipliers: t = %s | Bonferroni (m = %d) = %s | Scheffé = %s"),
            fmt_num(fx$t_pont, 3), fx$m_bonf, fmt_num(fx$t_bonf, 3), fmt_num(fx$m_scheffe, 3)
          )
        }

        ggplot2::ggplot(df_f, ggplot2::aes(x = x)) +
          ggplot2::geom_ribbon(ggplot2::aes(ymin = sch_inf, ymax = sch_sup), fill = p$destaque, alpha = 0.16) +
          ggplot2::geom_line(ggplot2::aes(y = sch_inf), colour = p$destaque, linewidth = 0.95) +
          ggplot2::geom_line(ggplot2::aes(y = sch_sup), colour = p$destaque, linewidth = 0.95) +
          ggplot2::geom_line(ggplot2::aes(y = bonf_inf), colour = p$referencia, linetype = "dashed", linewidth = 1.0) +
          ggplot2::geom_line(ggplot2::aes(y = bonf_sup), colour = p$referencia, linetype = "dashed", linewidth = 1.0) +
          ggplot2::geom_line(ggplot2::aes(y = ic_inf), colour = p$apoio, linetype = "dotted", linewidth = 0.9) +
          ggplot2::geom_line(ggplot2::aes(y = ic_sup), colour = p$apoio, linetype = "dotted", linewidth = 0.9) +
          ggplot2::geom_line(ggplot2::aes(y = fit), colour = p$linha, linewidth = 1.05) +
          ggplot2::geom_vline(xintercept = fx$z_pred, colour = p$secundario, linetype = "dotdash", linewidth = 0.75) +
          ggplot2::geom_point(
            data = reg$df,
            ggplot2::aes(x = x, y = y),
            inherit.aes = FALSE,
            colour = p$texto,
            size = 2.2,
            alpha = 0.8
          ) +
          ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          ggplot2::labs(
            title = sprintf(
              tr("Banda global de Scheffé vs. Bonferroni (confiança = %s)", "Whole-line Scheffé vs. Bonferroni band (confidence = %s)"),
              fmt_pct(1 - reg$alpha, 0)
            ),
            subtitle = cruz_txt,
            x = reg$eixo_x,
            y = reg$eixo_y,
            caption = com_cores(
              tr(
                "Faixa cheia {destaque_f}: Scheffé (reta inteira). Tracejado {referencia}: Bonferroni. Pontilhado {apoio}: IC pontual.",
                "Solid {destaque} band: Scheffé (whole line). {Referencia} dashed: Bonferroni. {Apoio} dotted: pointwise CI."
              ),
              modo()
            )
          ) +
          tema_grafico(modo())
      } else {
        df_f <- fx$faixas
        pt_z <- data.frame(
          x = fx$z_pred,
          fit = fx$y_hat_z,
          ic_lo = fx$ic_z[1L],
          ic_hi = fx$ic_z[2L],
          ip_lo = fx$ip_z[1L],
          ip_hi = fx$ip_z[2L]
        )

        ggplot2::ggplot(df_f, ggplot2::aes(x = x)) +
          ggplot2::geom_ribbon(ggplot2::aes(ymin = ip_inf, ymax = ip_sup), fill = p$referencia, alpha = 0.14) +
          ggplot2::geom_line(ggplot2::aes(y = ip_inf), colour = p$referencia, linetype = "dashed", linewidth = 0.85) +
          ggplot2::geom_line(ggplot2::aes(y = ip_sup), colour = p$referencia, linetype = "dashed", linewidth = 0.85) +
          ggplot2::geom_ribbon(ggplot2::aes(ymin = ic_inf, ymax = ic_sup), fill = p$destaque, alpha = 0.25) +
          ggplot2::geom_line(ggplot2::aes(y = fit), colour = p$destaque, linewidth = 1.15) +
          ggplot2::geom_vline(xintercept = reg$x_bar, colour = p$apoio, linetype = "dotted", linewidth = 0.8) +
          ggplot2::geom_errorbar(
            data = pt_z,
            ggplot2::aes(x = x, ymin = ip_lo, ymax = ip_hi),
            inherit.aes = FALSE,
            colour = p$referencia,
            width = 0,
            linewidth = 1.2
          ) +
          ggplot2::geom_errorbar(
            data = pt_z,
            ggplot2::aes(x = x, ymin = ic_lo, ymax = ic_hi),
            inherit.aes = FALSE,
            colour = p$destaque,
            width = 0,
            linewidth = 2.2
          ) +
          ggplot2::geom_point(
            data = pt_z,
            ggplot2::aes(x = x, y = fit),
            inherit.aes = FALSE,
            shape = 21,
            size = 3.3,
            stroke = 1.1,
            fill = p$destaque,
            colour = p$fundo
          ) +
          ggplot2::geom_point(
            data = reg$df,
            ggplot2::aes(x = x, y = y),
            inherit.aes = FALSE,
            colour = p$texto,
            size = 2.2,
            alpha = 0.8
          ) +
          ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          ggplot2::labs(
            title = sprintf(
              tr("X = %s: IC = %s | IP = %s", "X = %s: CI = %s | PI = %s"),
              fmt_num(fx$z_pred, 1),
              fmt_ic(fx$ic_z[1L], fx$ic_z[2L], 2),
              fmt_ic(fx$ip_z[1L], fx$ip_z[2L], 2)
            ),
            subtitle = if (fx$extrapolado) {
              sprintf(
                tr("Aviso: X = %s extrapola o intervalo amostral [%s; %s]", "Warning: X = %s extrapolates beyond sample range [%s, %s]"),
                fmt_num(fx$z_pred, 2), fmt_num(fx$x_min, 2), fmt_num(fx$x_max, 2)
              )
            } else {
              sprintf(
                tr("Largura mínima na média de X (%s); DP residual = %s (gl = %d)", "Minimum width at sample mean of X (%s); residual SD = %s (df = %d)"),
                fmt_num(reg$x_bar, 2), fmt_num(reg$s_e, 2), reg$gl_res
              )
            },
            x = reg$eixo_x,
            y = reg$eixo_y,
            caption = com_cores(
              tr(
                "Faixa interna {destaque_f}: IC para E(Y|X). Faixa tracejada {referencia_f}: IP para nova Y. Pontilhado {apoio}: média de X.",
                "Inner {destaque} band: CI for E(Y|X). Outer {referencia} dashed band: PI for future Y. {Apoio} dotted line: mean of X."
              ),
              modo()
            )
          ) +
          tema_grafico(modo())
      }
    }, alt = shiny::reactive({
      reg <- reg_inf()
      fx <- faixas_inf()
      sprintf_p(
        tr(
          "Gráfico de inferência na regressão (n = %d): β̂ = %s, t = %s (valor-p = %s), em X = %s o IC é %s e o IP é %s.",
          "Regression inference plot (n = %d): β̂ = %s, t = %s (p-value = %s), at X = %s the CI is %s and the PI is %s."
        ),
        reg$n,
        fmt_num(reg$beta_hat, reg$digitos),
        fmt_num(reg$t_beta_h0, 2),
        fmt_p_app(reg$p_beta_h0),
        fmt_num(fx$z_pred, 2),
        fmt_ic(fx$ic_z[1L], fx$ic_z[2L], reg$digitos),
        fmt_ic(fx$ip_z[1L], fx$ip_z[2L], reg$digitos)
      )
    }))

    output$tabela_coefs_inf <- shiny::renderUI({
      reg <- reg_inf()
      dig <- reg$digitos
      conf_lbl <- sprintf(tr("IC %s", "%s CI"), fmt_pct(1 - reg$alpha, 0))

      termos <- c(
        tr("Intercepto (α)", "Intercept (α)"),
        sprintf(tr("Inclinação (H₀: β = %s)", "Slope (H₀: β = %s)"), fmt_num(reg$beta0_h0, 2))
      )
      ests <- c(fmt_num(reg$alpha_hat, dig), fmt_num(reg$beta_hat, dig))
      eps <- c(fmt_num(reg$ep_alpha, max(dig, 3L)), fmt_num(reg$ep_beta, max(dig, 3L)))
      ts <- c(fmt_num(reg$t_alpha, 2), fmt_num(reg$t_beta_h0, 2))
      ps <- c(fmt_p_app(reg$p_alpha), fmt_p_app(reg$p_beta_h0))
      ics <- c(
        fmt_ic(reg$ic_alpha[1L], reg$ic_alpha[2L], dig),
        fmt_ic(reg$ic_beta[1L], reg$ic_beta[2L], dig)
      )

      df_c <- data.frame(Termo = termos, Est = ests, EP = eps, t = ts, p = ps, IC = ics, stringsAsFactors = FALSE)
      names(df_c) <- c(
        tr("Parâmetro", "Parameter"),
        tr("Est.", "Est."),
        tr("EP", "SE"),
        "t",
        tr("valor-p", "p-value"),
        conf_lbl
      )
      tabela_html(df_c, classes = c("", "num", "num", "num", "num", "num"))
    })

    output$tabela_anova_inf <- shiny::renderUI({
      reg <- reg_inf()
      df_a <- data.frame(
        Fonte = c(
          tr("Regressão", "Regression"),
          tr("Resíduo", "Residual"),
          tr("Total", "Total")
        ),
        GL = c(as.character(reg$gl_reg), as.character(reg$gl_res), as.character(reg$gl_tot)),
        SQ = c(fmt_num(reg$sq_reg, 2), fmt_num(reg$sq_res, 2), fmt_num(reg$sq_tot, 2)),
        QM = c(fmt_num(reg$qm_reg, 2), fmt_num(reg$qm_res, 2), fmt_num(reg$qm_tot, 2)),
        Fval = c(fmt_num(reg$f_val, 2), "—", "—"),
        pval = c(fmt_p_app(reg$p_f), "—", "—"),
        stringsAsFactors = FALSE
      )
      names(df_a) <- c(
        tr("Fonte (ANOVA)", "Source (ANOVA)"),
        tr("gl", "df"),
        tr("SQ", "SS"),
        tr("QM", "MS"),
        "F",
        tr("valor-p", "p-value")
      )

      shiny::tagList(
        tabela_html(df_a, classes = c("", "num", "num", "num", "num", "num")),
        shiny::p(
          class = "small text-muted mt-1 mb-0",
          sprintf(
            tr(
              "Identidade sob H₀: β = 0: t² = (%s)² = %s = F, idêntico ao teste da correlação t = r√(n − 2)/√(1 − r²) = %s.",
              "Identity under H₀: β = 0: t² = (%s)² = %s = F, identical to the correlation test t = r√(n − 2)/√(1 − r²) = %s."
            ),
            fmt_num(reg$t_beta0, 2), fmt_num(reg$f_val, 2), fmt_num(reg$t_corr, 2)
          )
        )
      )
    })

    output$tabela_bandas_z <- shiny::renderUI({
      reg <- reg_inf()
      fx <- faixas_inf()
      dig <- reg$digitos

      df_b <- data.frame(
        Tipo = c(
          tr("IC pontual de μ(z)", "Pointwise CI for μ(z)"),
          sprintf(tr("Bonferroni (m = %d)", "Bonferroni (m = %d)"), fx$m_bonf),
          tr("Scheffé (reta inteira)", "Scheffé (entire line)"),
          tr("Predição IP de Y₀(z)", "Prediction PI for Y₀(z)")
        ),
        Mult = c(
          fmt_num(fx$t_pont, 3),
          fmt_num(fx$t_bonf, 3),
          fmt_num(fx$m_scheffe, 3),
          fmt_num(fx$t_pont, 3)
        ),
        EP = c(
          fmt_num(fx$ep_media_z, dig),
          fmt_num(fx$ep_media_z, dig),
          fmt_num(fx$ep_media_z, dig),
          fmt_num(fx$ep_pred_z, dig)
        ),
        Intervalo = c(
          fmt_ic(fx$ic_z[1L], fx$ic_z[2L], dig),
          fmt_ic(fx$bonf_z[1L], fx$bonf_z[2L], dig),
          fmt_ic(fx$scheffe_z[1L], fx$scheffe_z[2L], dig),
          fmt_ic(fx$ip_z[1L], fx$ip_z[2L], dig)
        ),
        stringsAsFactors = FALSE
      )
      names(df_b) <- c(
        sprintf(tr("Intervalo em X = %s", "Interval at X = %s"), fmt_num(fx$z_pred, 2)),
        tr("Mult.", "Mult."),
        tr("EP", "SE"),
        fmt_pct(1 - reg$alpha, 0)
      )
      tabela_html(df_b, classes = c("", "num", "num", "num"))
    })
  })
}
