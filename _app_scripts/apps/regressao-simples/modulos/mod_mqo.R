# =============================================================================
# Script:  mod_mqo.R (Aba 1: Mínimos quadrados, geometria da reta e R²)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-17
#
# Entrada:
#   - Preset verificado dos livros ou simulação linear com base padronizada fixa,
#     modelo de comparação (reta manual, média constante, regressão inversa X em Y
#     ou reta pela origem) e controles de intercepto e inclinação
# Saída:
#   - Value boxes, diagrama de dispersão com centro de gravidade e segmentos de
#     resíduo, tabelas comparativas e de propriedades algébricas do MQO, cartões
#     Entenda e Cuidados e atualização de reg_reativa para as Abas 2 e 3
# =============================================================================

mod_mqo_ui <- function(id) {
  ns <- shiny::NS(id)
  pr_lista <- presets_mqo()
  escolhas_pr <- stats::setNames(names(pr_lista), purrr::map_chr(pr_lista, "rotulo"))

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 345,
      shiny::selectInput(
        ns("preset_mqo"),
        tr("Exemplo dos livros ou simulação", "Textbook example or simulation"),
        choices = escolhas_pr,
        selected = "mb_16_1_reacao"
      ),
      shiny::uiOutput(ns("nota_preset_mqo")),
      shiny::conditionalPanel(
        condition = "input.preset_mqo == 'sim_linear'",
        ns = ns,
        shiny::sliderInput(
          ns("n_sim"),
          tr("Tamanho da amostra (n)", "Sample size (n)"),
          min = 10, max = 150, value = 40, step = 5
        ),
        shiny::sliderInput(
          ns("b0_sim"),
          tr("Intercepto verdadeiro (α)", "True intercept (α)"),
          min = -10, max = 30, value = 10, step = 1
        ),
        shiny::sliderInput(
          ns("b1_sim"),
          tr("Inclinação verdadeira (β)", "True slope (β)"),
          min = -3, max = 3, value = 1.5, step = 0.25
        ),
        shiny::sliderInput(
          ns("se_sim"),
          tr("Desvio padrão do erro (σₑ)", "Error standard deviation (σₑ)"),
          min = 0.5, max = 12, value = 3.5, step = 0.5
        ),
        shiny::actionButton(
          ns("sortear_mqo"),
          tr("Sortear nova amostra", "Draw new sample"),
          class = "btn-sm btn-primary mb-2"
        )
      ),
      shiny::radioButtons(
        ns("comp_mqo"),
        tr("Reta de comparação no gráfico", "Comparison line on plot"),
        choices = stats::setNames(
          c("manual", "media", "inversa", "origem"),
          c(
            tr("Reta candidata manual (a + b·x)", "Manual candidate line (a + b·x)"),
            tr("Média constante ȳ (Regra 1, b = 0)", "Constant mean ȳ (Rule 1, b = 0)"),
            tr("Regressão inversa de X em Y", "Inverse X-on-Y regression"),
            tr("Reta pela origem (α = 0)", "Regression through the origin (α = 0)")
          )
        ),
        selected = "manual"
      ),
      shiny::conditionalPanel(
        condition = "input.comp_mqo == 'manual'",
        ns = ns,
        shiny::div(
          class = "d-flex gap-2 mb-2 flex-wrap",
          shiny::actionButton(
            ns("btn_igualar_mqo"),
            tr("Igualar ao MQO", "Match OLS"),
            class = "btn-sm btn-outline-primary"
          ),
          shiny::actionButton(
            ns("btn_igualar_media"),
            tr("Igualar à média ȳ", "Match mean ȳ"),
            class = "btn-sm btn-outline-secondary"
          )
        ),
        shiny::sliderInput(
          ns("a_man"),
          tr("Intercepto candidato (a)", "Candidate intercept (a)"),
          min = 40, max = 140, value = 90, step = 0.5
        ),
        shiny::sliderInput(
          ns("b_man"),
          tr("Inclinação candidata (b)", "Candidate slope (b)"),
          min = -1.0, max = 2.5, value = 0.55, step = 0.05
        )
      ),
      shiny::checkboxInput(
        ns("mostrar_seg"),
        tr("Mostrar segmentos de resíduo", "Show residual segments"),
        value = TRUE
      )
    ),
    bslib::layout_columns(
      fill = FALSE,
      bslib::value_box(
        title = tr("Reta ajustada de MQO (Y em X)", "Fitted OLS line (Y on X)"),
        value = shiny::textOutput(ns("vb_eq_mqo")),
        shiny::textOutput(ns("vb_eq_mqo_sub")),
        theme = "primary"
      ),
      bslib::value_box(
        title = tr("Coeficiente de determinação (R²)", "Coefficient of determination (R²)"),
        value = shiny::textOutput(ns("vb_r2_mqo")),
        shiny::textOutput(ns("vb_r2_mqo_sub")),
        theme = "info"
      ),
      bslib::value_box(
        title = shiny::textOutput(ns("vb_comp_titulo")),
        value = shiny::textOutput(ns("vb_comp_sq")),
        shiny::textOutput(ns("vb_comp_sub")),
        theme = NULL
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(shiny::textOutput(ns("titulo_graf_mqo"))),
        bslib::card_body(shiny::plotOutput(ns("grafico_mqo"), height = "390px"))
      ),
      bslib::card(
        bslib::card_header(tr("Comparação de retas e propriedades algébricas", "Line comparison and algebraic properties")),
        bslib::card_body(
          shiny::uiOutput(ns("tabela_comp_mqo")),
          shiny::hr(),
          shiny::uiOutput(ns("tabela_prop_mqo")),
          shiny::uiOutput(ns("nota_extra_comp"))
        )
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(texto_mqo_reg())
      ),
      cartao_cuidados(tr("Cuidados", "Watch out"), cuidados_mqo_reg())
    )
  )
}

configurar_sliders_manuais <- function(reg, modo_alvo = c("deslocado", "mqo", "media")) {
  modo_alvo <- match.arg(modo_alvo)
  amp_a <- max(abs(reg$y_bar - reg$alpha_hat) * 1.5, 4 * reg$ep_alpha, abs(reg$alpha_hat) * 0.4, 2)
  passo_a <- signif(amp_a / 160, 1)
  centro_a <- 0.5 * (reg$alpha_hat + reg$y_bar)
  min_a <- floor((centro_a - amp_a) / passo_a) * passo_a
  max_a <- ceiling((centro_a + amp_a) / passo_a) * passo_a

  amp_b <- max(abs(reg$beta_hat) * 1.6, 5 * reg$ep_beta, 0.5)
  passo_b <- signif(amp_b / 160, 1)
  min_b <- floor((reg$beta_hat - amp_b) / passo_b) * passo_b
  max_b <- ceiling((reg$beta_hat + amp_b) / passo_b) * passo_b
  min_b <- min(min_b, 0)
  max_b <- max(max_b, 0)

  val_a <- switch(modo_alvo,
    mqo = round(reg$alpha_hat / passo_a) * passo_a,
    media = round(reg$y_bar / passo_a) * passo_a,
    deslocado = round((0.65 * reg$alpha_hat + 0.35 * reg$y_bar) / passo_a) * passo_a
  )
  val_b <- switch(modo_alvo,
    mqo = round(reg$beta_hat / passo_b) * passo_b,
    media = 0,
    deslocado = round((0.65 * reg$beta_hat) / passo_b) * passo_b
  )

  list(
    min_a = min_a, max_a = max_a, val_a = val_a, passo_a = passo_a,
    min_b = min_b, max_b = max_b, val_b = val_b, passo_b = passo_b
  )
}

mod_mqo_server <- function(id, modo, reg_reativa) {
  shiny::moduleServer(id, function(input, output, session) {
    base_z <- shiny::reactiveVal(gerar_base_reg())

    shiny::observeEvent(input$sortear_mqo, {
      base_z(gerar_base_reg())
    }, ignoreInit = TRUE)

    n_sim_d <- shiny::reactive(input$n_sim) |> shiny::debounce(200)
    b0_sim_d <- shiny::reactive(input$b0_sim) |> shiny::debounce(200)
    b1_sim_d <- shiny::reactive(input$b1_sim) |> shiny::debounce(200)
    se_sim_d <- shiny::reactive(input$se_sim) |> shiny::debounce(200)
    a_man_d <- shiny::reactive(input$a_man) |> shiny::debounce(150)
    b_man_d <- shiny::reactive(input$b_man) |> shiny::debounce(150)

    res <- shiny::reactive({
      shiny::req(input$preset_mqo)
      pr <- presets_mqo()[[input$preset_mqo]]
      shiny::req(!is.null(pr))

      if (isTRUE(pr$simulado)) {
        shiny::req(is.finite(n_sim_d()), is.finite(b0_sim_d()), is.finite(b1_sim_d()), is.finite(se_sim_d()))
        df_uso <- montar_df_simulado_reg(
          base_z = base_z(),
          n = n_sim_d(),
          beta0 = b0_sim_d(),
          beta1 = b1_sim_d(),
          sigma_e = se_sim_d(),
          cenario = "linear"
        )
        rot_curto <- sprintf(
          tr("Simulação linear (n = %d, α = %s, β = %s, σₑ = %s)", "Linear simulation (n = %d, α = %s, β = %s, σₑ = %s)"),
          as.integer(n_sim_d()), fmt_num(b0_sim_d(), 1), fmt_num(b1_sim_d(), 2), fmt_num(se_sim_d(), 1)
        )
      } else {
        df_uso <- pr$df
        rot_curto <- pr$curto
      }

      reg <- calcular_mqo_completo(
        df = df_uso,
        alpha = 0.05,
        beta0_h0 = 0,
        rotulo_curto = rot_curto,
        eixo_x = pr$eixo_x,
        eixo_y = pr$eixo_y,
        digitos = pr$digitos
      )
      # Ponto z sugerido para a Aba 2 quando ela usa os dados desta aba
      reg$z_padrao <- pr$z_padrao
      reg
    })

    shiny::observe({
      reg_reativa(res())
    })

    shiny::observeEvent(input$preset_mqo, {
      reg <- res()
      cfg <- configurar_sliders_manuais(reg, "deslocado")
      shiny::updateSliderInput(session, "a_man", min = cfg$min_a, max = cfg$max_a, value = cfg$val_a, step = cfg$passo_a)
      shiny::updateSliderInput(session, "b_man", min = cfg$min_b, max = cfg$max_b, value = cfg$val_b, step = cfg$passo_b)
    }, ignoreInit = TRUE)

    # Na simulação, a reta ajustada muda com os parâmetros: os sliders da reta manual acompanham
    shiny::observeEvent(list(base_z(), n_sim_d(), b0_sim_d(), b1_sim_d(), se_sim_d()), {
      shiny::req(isTRUE(presets_mqo()[[input$preset_mqo]]$simulado))
      cfg <- configurar_sliders_manuais(res(), "deslocado")
      shiny::updateSliderInput(session, "a_man", min = cfg$min_a, max = cfg$max_a, value = cfg$val_a, step = cfg$passo_a)
      shiny::updateSliderInput(session, "b_man", min = cfg$min_b, max = cfg$max_b, value = cfg$val_b, step = cfg$passo_b)
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$btn_igualar_mqo, {
      reg <- res()
      cfg <- configurar_sliders_manuais(reg, "mqo")
      shiny::updateSliderInput(session, "a_man", min = cfg$min_a, max = cfg$max_a, value = cfg$val_a, step = cfg$passo_a)
      shiny::updateSliderInput(session, "b_man", min = cfg$min_b, max = cfg$max_b, value = cfg$val_b, step = cfg$passo_b)
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$btn_igualar_media, {
      reg <- res()
      cfg <- configurar_sliders_manuais(reg, "media")
      shiny::updateSliderInput(session, "a_man", min = cfg$min_a, max = cfg$max_a, value = cfg$val_a, step = cfg$passo_a)
      shiny::updateSliderInput(session, "b_man", min = cfg$min_b, max = cfg$max_b, value = cfg$val_b, step = cfg$passo_b)
    }, ignoreInit = TRUE)

    comp_ativa <- shiny::reactive({
      reg <- res()
      modo_c <- input$comp_mqo
      shiny::req(!is.null(modo_c))

      if (identical(modo_c, "media")) {
        a_c <- reg$y_bar
        b_c <- 0
        rot <- tr("Média constante ȳ (Regra 1)", "Constant mean ȳ (Rule 1)")
      } else if (identical(modo_c, "inversa")) {
        a_c <- reg$alpha_inv_y
        b_c <- reg$beta_inv_y
        rot <- tr("Regressão inversa (X em Y)", "Inverse regression (X on Y)")
      } else if (identical(modo_c, "origem")) {
        a_c <- 0
        b_c <- reg$beta_orig
        rot <- tr("Reta pela origem (α = 0)", "Line through origin (α = 0)")
      } else {
        a_in <- if (is.finite(a_man_d())) a_man_d() else reg$alpha_hat
        b_in <- if (is.finite(b_man_d())) b_man_d() else reg$beta_hat
        cfg <- configurar_sliders_manuais(reg, "mqo")
        if (abs(a_in - reg$alpha_hat) <= 0.55 * cfg$passo_a && abs(b_in - reg$beta_hat) <= 0.55 * cfg$passo_b) {
          a_c <- reg$alpha_hat
          b_c <- reg$beta_hat
        } else if (abs(a_in - reg$y_bar) <= 0.55 * cfg$passo_a && abs(b_in) <= 0.55 * cfg$passo_b) {
          a_c <- reg$y_bar
          b_c <- 0
        } else {
          a_c <- a_in
          b_c <- b_in
        }
        rot <- tr("Reta candidata manual", "Manual candidate line")
      }

      valida <- is.finite(a_c) && is.finite(b_c)
      y_cand <- if (valida) a_c + b_c * reg$df$x else rep(NA_real_, reg$n)
      sq_cand <- if (valida) sum((reg$df$y - y_cand)^2) else NA_real_
      excesso <- if (valida && reg$sq_res > 1e-12) (sq_cand - reg$sq_res) / reg$sq_res else 0
      r2_cand <- if (valida && reg$sq_tot > 0) 1 - sq_cand / reg$sq_tot else NA_real_

      list(
        modo = modo_c,
        valida = valida,
        rotulo = rot,
        a = a_c,
        b = b_c,
        y_hat = y_cand,
        sq = sq_cand,
        excesso = max(0, excesso),
        r2_cent = r2_cand
      )
    })

    output$nota_preset_mqo <- shiny::renderUI({
      pr <- presets_mqo()[[input$preset_mqo]]
      shiny::req(!is.null(pr))
      shiny::p(class = "small text-muted mb-2", pr$nota)
    })

    output$vb_eq_mqo <- shiny::renderText({
      reg <- res()
      fmt_eq_reta(reg$alpha_hat, reg$beta_hat, dig_a = reg$digitos, dig_b = reg$digitos)
    })

    output$vb_eq_mqo_sub <- shiny::renderText({
      reg <- res()
      sprintf(
        tr("Centro (x̄; ȳ) = (%s; %s) | r = %s (n = %d)", "Center (x̄, ȳ) = (%s, %s) | r = %s (n = %d)"),
        fmt_num(reg$x_bar, 2), fmt_num(reg$y_bar, 2), fmt_num(reg$r_corr, 3), reg$n
      )
    })

    output$vb_r2_mqo <- shiny::renderText({
      fmt_pct(res()$r2, 1)
    })

    output$vb_r2_mqo_sub <- shiny::renderText({
      reg <- res()
      sprintf(
        tr("SQReg = %s | SQRes = %s | Sᵧ = %s → Sₑ = %s", "SSReg = %s | SSRes = %s | Sᵧ = %s → Sₑ = %s"),
        fmt_num(reg$sq_reg, 2), fmt_num(reg$sq_res, 2), fmt_num(reg$s_y, 2), fmt_num(reg$s_e, 2)
      )
    })

    output$vb_comp_titulo <- shiny::renderText({
      sprintf(tr("SQ vertical: %s", "Vertical SS: %s"), comp_ativa()$rotulo)
    })

    output$vb_comp_sq <- shiny::renderText({
      ca <- comp_ativa()
      if (!ca$valida) return(tr("Indefinida (r ≈ 0)", "Undefined (r ≈ 0)"))
      fmt_num(ca$sq, 2)
    })

    output$vb_comp_sub <- shiny::renderText({
      reg <- res()
      ca <- comp_ativa()
      if (!ca$valida) {
        return(tr("Inclinação X em Y nula: reta vertical", "Zero X-on-Y slope: vertical line"))
      }
      if (ca$excesso < 1e-6) {
        tr("Mínimo global atingido (= SQRes do MQO)", "Global minimum achieved (= OLS SSRes)")
      } else {
        sprintf(
          tr("+%s acima do mínimo de MQO (%s)", "+%s above the OLS minimum (%s)"),
          fmt_pct(ca$excesso, 1), fmt_num(reg$sq_res, 2)
        )
      }
    })

    output$titulo_graf_mqo <- shiny::renderText({
      ca <- comp_ativa()
      if (identical(ca$modo, "inversa")) {
        tr("Dispersão: resíduos verticais (Y em X) vs. horizontais (X em Y)", "Scatterplot: vertical (Y on X) vs. horizontal (X on Y) residuals")
      } else {
        tr("Diagrama de dispersão, centro de gravidade e mínimos quadrados", "Scatterplot, center of gravity and least squares")
      }
    })

    output$grafico_mqo <- shiny::renderPlot({
      reg <- res()
      ca <- comp_ativa()
      p <- paleta_modo(modo())
      df_p <- reg$df
      df_p$y_cand <- ca$y_hat

      g <- ggplot2::ggplot(df_p, ggplot2::aes(x = x, y = y))

      if (isTRUE(input$mostrar_seg)) {
        if (identical(ca$modo, "inversa") && reg$inv_valida) {
          df_p$x_hat_inv <- (reg$x_bar - reg$b_xy * reg$y_bar) + reg$b_xy * df_p$y
          g <- g +
            ggplot2::geom_segment(
              data = df_p,
              ggplot2::aes(x = x_hat_inv, xend = x, y = y, yend = y),
              colour = p$referencia,
              linetype = "dotted",
              linewidth = 0.65,
              alpha = 0.7
            ) +
            ggplot2::geom_segment(
              ggplot2::aes(x = x, xend = x, y = ajustado, yend = y),
              colour = p$destaque,
              linewidth = 0.6,
              alpha = 0.5
            )
        } else {
          if (ca$valida && ca$excesso >= 1e-6) {
            g <- g +
              ggplot2::geom_segment(
                data = df_p,
                ggplot2::aes(x = x, xend = x, y = y_cand, yend = y),
                colour = p$referencia,
                linetype = "dotted",
                linewidth = 0.65,
                alpha = 0.65
              )
          }
          g <- g +
            ggplot2::geom_segment(
              ggplot2::aes(x = x, xend = x, y = ajustado, yend = y),
              colour = p$destaque,
              linewidth = 0.65,
              alpha = 0.55
            )
        }
      }

      if (ca$valida) {
        g <- g +
          ggplot2::geom_abline(
            intercept = ca$a,
            slope = ca$b,
            colour = p$referencia,
            linetype = "dashed",
            linewidth = 1.05
          )
      }

      g <- g +
        ggplot2::geom_abline(
          intercept = reg$alpha_hat,
          slope = reg$beta_hat,
          colour = p$destaque,
          linewidth = 1.2
        ) +
        ggplot2::geom_point(colour = p$texto, size = 2.45, alpha = 0.82) +
        ggplot2::geom_point(
          data = data.frame(x = reg$x_bar, y = reg$y_bar),
          ggplot2::aes(x = x, y = y),
          inherit.aes = FALSE,
          shape = 23,
          size = 3.8,
          stroke = 1.05,
          fill = p$apoio,
          colour = p$fundo
        ) +
        ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
        ggplot2::scale_y_continuous(labels = rotulos_eixo())

      sub_txt <- if (identical(ca$modo, "inversa") && reg$inv_valida) {
        sprintf(
          tr("Inclinações: b(Y|X) = %s e b(X|Y) = %s (produto = r² = %s)", "Slopes: b(Y|X) = %s and b(X|Y) = %s (product = r² = %s)"),
          fmt_num(reg$beta_hat, 3), fmt_num(reg$b_xy, 3), fmt_num(reg$r2, 3)
        )
      } else if (ca$valida) {
        sprintf(
          tr("SQ vertical comparada = %s (mínimo MQO = %s)", "Compared vertical SS = %s (OLS minimum = %s)"),
          fmt_num(ca$sq, 2), fmt_num(reg$sq_res, 2)
        )
      } else {
        NULL
      }

      leg_cap <- if (identical(ca$modo, "inversa")) {
        com_cores(
          tr(
            "Linha cheia {destaque_f}: MQO de Y em X. Tracejado {referencia}: X em Y. Losango {apoio}: centro das médias.",
            "Solid {destaque} line: OLS of Y on X. {Referencia} dashed line: X on Y. {Apoio} diamond: sample center."
          ),
          modo()
        )
      } else {
        com_cores(
          tr(
            "Linha cheia {destaque_f}: MQO. Tracejado {referencia}: reta comparada. Losango {apoio}: centro das médias.",
            "Solid {destaque} line: OLS. {Referencia} dashed line: compared line. {Apoio} diamond: sample center."
          ),
          modo()
        )
      }

      g +
        ggplot2::labs(
          title = sprintf(
            tr("SQRes = %s | SQTot = %s | R² = %s (r = %s)", "SSRes = %s | SSTot = %s | R² = %s (r = %s)"),
            fmt_num(reg$sq_res, 2), fmt_num(reg$sq_tot, 2), fmt_pct(reg$r2, 1), fmt_num(reg$r_corr, 3)
          ),
          subtitle = sub_txt,
          x = reg$eixo_x,
          y = reg$eixo_y,
          caption = leg_cap
        ) +
        tema_grafico(modo())
    }, alt = shiny::reactive({
      reg <- res()
      ca <- comp_ativa()
      sprintf(
        tr(
          "Diagrama de dispersão com n = %d pontos, reta de MQO com R² = %s (SQRes = %s) e modelo comparado (%s).",
          "Scatterplot with n = %d points, OLS line with R² = %s (SSRes = %s) and compared model (%s)."
        ),
        reg$n, fmt_pct(reg$r2, 1), fmt_num(reg$sq_res, 2), ca$rotulo
      )
    }))

    output$tabela_comp_mqo <- shiny::renderUI({
      reg <- res()
      ca <- comp_ativa()
      dig <- reg$digitos

      sq_inv <- if (reg$inv_valida) {
        sum((reg$df$y - (reg$alpha_inv_y + reg$beta_inv_y * reg$df$x))^2)
      } else {
        NA_real_
      }
      r2_inv <- if (is.finite(sq_inv) && reg$sq_tot > 0) 1 - sq_inv / reg$sq_tot else NA_real_

      modelos <- c(
        tr("MQO (Y em X)", "OLS (Y on X)"),
        tr("Média ȳ (Regra 1)", "Mean ȳ (Rule 1)"),
        tr("Inversa (X em Y)", "Inverse (X on Y)"),
        tr("Pela origem (α = 0)", "Through origin (α = 0)")
      )
      equacoes <- c(
        fmt_eq_reta(reg$alpha_hat, reg$beta_hat, dig_a = dig, dig_b = dig),
        sprintf("ŷ = %s", fmt_num(reg$y_bar, dig)),
        if (reg$inv_valida) fmt_eq_reta(reg$alpha_inv_y, reg$beta_inv_y, dig_a = dig, dig_b = dig) else "—",
        sprintf("ŷ = %s·x", fmt_num(reg$beta_orig, max(dig, 3L)))
      )
      sqs <- c(
        fmt_num(reg$sq_res, 2),
        fmt_num(reg$sq_tot, 2),
        if (is.finite(sq_inv)) fmt_num(sq_inv, 2) else "—",
        fmt_num(reg$sq_res_orig, 2)
      )
      r2s <- c(
        fmt_pct(reg$r2, 1),
        fmt_pct(0, 1),
        if (is.finite(r2_inv)) fmt_pct(r2_inv, 1) else "—",
        if (is.finite(reg$r2_orig_cent)) fmt_pct(reg$r2_orig_cent, 1) else "—"
      )

      if (identical(ca$modo, "manual") && ca$valida) {
        modelos <- c(modelos, tr("Candidata manual", "Manual candidate"))
        equacoes <- c(equacoes, fmt_eq_reta(ca$a, ca$b, dig_a = dig, dig_b = dig))
        sqs <- c(sqs, fmt_num(ca$sq, 2))
        r2s <- c(r2s, if (is.finite(ca$r2_cent)) fmt_pct(ca$r2_cent, 1) else "—")
      }

      df_tab <- data.frame(
        Modelo = modelos,
        Equacao = equacoes,
        SQ = sqs,
        R2 = r2s,
        stringsAsFactors = FALSE
      )
      names(df_tab) <- c(
        tr("Modelo", "Model"),
        tr("Equação no plano (X, Y)", "Equation on (X, Y)"),
        tr("SQ vertical", "Vertical SS"),
        tr("R² centr.", "Cent. R²")
      )
      tabela_html(df_tab, classes = c("", "leitura", "num", "num"))
    })

    output$tabela_prop_mqo <- shiny::renderUI({
      reg <- res()
      df_p <- data.frame(
        Propriedade = c(
          tr("Somas centradas (Sₓₓ; Sₓᵧ; Sᵧᵧ)", "Centered sums (Sₓₓ; Sₓᵧ; Sᵧᵧ)"),
          tr("Ortogonalidade (Σêᵢ; Σxᵢêᵢ)", "Orthogonality (Σêᵢ; Σxᵢêᵢ)"),
          tr("Inclinação padronizada (Sₓ/Sᵧ)·β̂", "Standardized slope (Sₓ/Sᵧ)·β̂"),
          tr("Dispersão marginal Sᵧ → residual Sₑ", "Marginal SD Sᵧ → residual SD Sₑ")
        ),
        Valor = c(
          sprintf("%s ; %s ; %s", fmt_num(reg$sxx, 2), fmt_num(reg$sxy, 2), fmt_num(reg$syy, 2)),
          sprintf("%s ; %s", fmt_num(reg$soma_res, 4), fmt_num(reg$soma_x_res, 4)),
          sprintf("r = %s (R² = %s)", fmt_num(reg$r_corr, 4), fmt_pct(reg$r2, 2)),
          sprintf("%s → %s (gl = %d)", fmt_num(reg$s_y, 3), fmt_num(reg$s_e, 3), reg$gl_res)
        ),
        stringsAsFactors = FALSE
      )
      names(df_p) <- c(
        tr("Identidade algébrica do MQO", "OLS algebraic identity"),
        tr("Valor na amostra", "Sample value")
      )
      tabela_html(df_p, classes = c("", "num"))
    })

    output$nota_extra_comp <- shiny::renderUI({
      reg <- res()
      ca <- comp_ativa()
      if (identical(ca$modo, "origem")) {
        shiny::p(
          class = "small text-muted mt-2 mb-0",
          sprintf(
            tr(
              "Reta pela origem (gl = n − 1 = %d): β̃ = %s, Sₑ₀ = %s, EP(β̃) = %s, t = %s e IC 95%% = %s. R² não centralizado (1 − SQRes₀/Σyᵢ²) = %s vs. R² centralizado = %s.",
              "Origin model (df = n − 1 = %d): β̃ = %s, Sₑ₀ = %s, SE(β̃) = %s, t = %s and 95%% CI = %s. Uncentered R² (1 − SSRes₀/Σyᵢ²) = %s vs. centered R² = %s."
            ),
            reg$n - 1L,
            fmt_num(reg$beta_orig, 4),
            fmt_num(reg$se_orig, 4),
            fmt_num(reg$ep_beta_orig, 4),
            fmt_num(reg$t_beta_orig, 2),
            fmt_ic(reg$ic_beta_orig[1L], reg$ic_beta_orig[2L], 4),
            fmt_pct(reg$r2_orig_nao_cent, 2),
            fmt_pct(reg$r2_orig_cent, 2)
          )
        )
      } else if (identical(ca$modo, "inversa") && reg$inv_valida) {
        shiny::p(
          class = "small text-muted mt-2 mb-0",
          sprintf(
            tr(
              "Regressão de X em Y: x̂ = %s %s %s·y. As duas retas cruzam-se em (x̄; ȳ) e satisfazem β̂(Y|X)·β̂(X|Y) = %s × %s = %s = r².",
              "X-on-Y regression: x̂ = %s %s %s·y. Both lines intersect at (x̄, ȳ) and satisfy β̂(Y|X)·β̂(X|Y) = %s × %s = %s = r²."
            ),
            fmt_num(reg$x_bar - reg$b_xy * reg$y_bar, 3),
            if (reg$b_xy >= 0) "+" else "−",
            fmt_num(abs(reg$b_xy), 3),
            fmt_num(reg$beta_hat, 3),
            fmt_num(reg$b_xy, 3),
            fmt_num(reg$beta_hat * reg$b_xy, 4)
          )
        )
      } else {
        NULL
      }
    })
  })
}
