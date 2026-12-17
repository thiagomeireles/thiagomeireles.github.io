# =============================================================================
# Script:  mod_residuos.R (Aba 3: Diagnóstico de resíduos, logs e robustez)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-17
#
# Entrada:
#   - Dados sincronizados da Aba 1, exemplos dos livros (Ex. 16.10 inflação,
#     Exs. 14.6–14.9 fecundidade, Ex. 16.13 vento, Exs. 12.4.2–12.4.4 potoroos
#     com e sem erro) ou cenários simulados; forma funcional, tipo de resíduo e
#     opção de retas resistentes/robustas
# Saída:
#   - Value boxes, gráfico de resíduos vs. valores ajustados, painel direito
#     (Q-Q normal type = 5, alavancagem vs. distância de Cook ou dispersão com
#     MQO, 3 grupos, LAD e Huber), tabelas de estimadores e pontos influentes,
#     e cartões Entenda e Cuidados
# =============================================================================

mod_residuos_ui <- function(id) {
  ns <- shiny::NS(id)
  pr_lista <- presets_residuos()
  escolhas_pr <- stats::setNames(names(pr_lista), purrr::map_chr(pr_lista, "rotulo"))

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 345,
      shiny::selectInput(
        ns("fonte_res"),
        tr("Conjunto de dados ou cenário", "Dataset or scenario"),
        choices = escolhas_pr,
        selected = "aba1"
      ),
      shiny::uiOutput(ns("nota_preset_res")),
      shiny::conditionalPanel(
        condition = "['sim_linear','sim_quadratico','sim_heteroced','sim_outlier'].indexOf(input.fonte_res) !== -1",
        ns = ns,
        shiny::actionButton(
          ns("sortear_res"),
          tr("Sortear nova amostra", "Draw new sample"),
          class = "btn-sm btn-primary mb-2"
        )
      ),
      shiny::selectInput(
        ns("forma_func"),
        tr("Forma funcional (transformação)", "Functional form (transformation)"),
        choices = stats::setNames(
          c("nivel_nivel", "log_nivel", "nivel_log", "log_log"),
          c(
            tr("Nível-nível (Y ~ X)", "Level-level (Y ~ X)"),
            tr("Log-nível (ln Y ~ X)", "Log-level (ln Y ~ X)"),
            tr("Nível-log (Y ~ ln X)", "Level-log (Y ~ ln X)"),
            tr("Log-log (ln Y ~ ln X)", "Log-log (ln Y ~ ln X)")
          )
        ),
        selected = "nivel_nivel"
      ),
      shiny::radioButtons(
        ns("tipo_res"),
        tr("Escala dos resíduos", "Residual scale"),
        choices = stats::setNames(
          c("estudentizado", "padronizado", "bruto"),
          c(
            tr("Estudentizado r̂ᵢ = êᵢ / [Sₑ√(1 − hᵢᵢ)]", "Studentized r̂ᵢ = êᵢ / [Sₑ√(1 − hᵢᵢ)]"),
            tr("Padronizado ẑᵢ = êᵢ / Sₑ", "Standardized ẑᵢ = êᵢ / Sₑ"),
            tr("Bruto êᵢ = yᵢ − ŷᵢ", "Raw êᵢ = yᵢ − ŷᵢ")
          )
        ),
        selected = "estudentizado"
      ),
      shiny::radioButtons(
        ns("vis_dir_res"),
        tr("Painel diagnóstico à direita", "Right diagnostic panel"),
        choices = stats::setNames(
          c("qq", "influencia", "dispersao_rob"),
          c(
            tr("Gráfico Q-Q normal (type = 5)", "Normal Q-Q plot (type = 5)"),
            tr("Alavancagem e Cook", "Leverage and Cook's D"),
            tr("Dispersão e retas robustas", "Scatter and robust lines")
          )
        ),
        selected = "qq"
      ),
      shiny::checkboxInput(
        ns("mostrar_robustas"),
        tr("Mostrar retas resistentes e robustas", "Show resistant and robust lines"),
        value = TRUE
      )
    ),
    bslib::layout_columns(
      fill = FALSE,
      bslib::value_box(
        title = tr("Ajuste MQO e leitura marginal", "OLS fit and slope interpretation"),
        value = shiny::textOutput(ns("vb_ajuste_res")),
        shiny::textOutput(ns("vb_ajuste_res_sub")),
        theme = "primary"
      ),
      bslib::value_box(
        title = tr("Homocedasticidade (Breusch-Pagan e White)", "Homoscedasticity (Breusch-Pagan and White)"),
        value = shiny::textOutput(ns("vb_het_res")),
        shiny::textOutput(ns("vb_het_res_sub")),
        theme = "info"
      ),
      bslib::value_box(
        title = tr("Observação mais influente (Cook Dᵢ)", "Most influential point (Cook's Dᵢ)"),
        value = shiny::textOutput(ns("vb_cook_res")),
        shiny::textOutput(ns("vb_cook_res_sub")),
        theme = NULL
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(6, 6)),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(tr("Resíduos vs. valores ajustados", "Residuals vs. fitted values")),
        bslib::card_body(shiny::plotOutput(ns("grafico_res_ajust"), height = "360px"))
      ),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(shiny::textOutput(ns("titulo_graf_dir_res"))),
        bslib::card_body(shiny::plotOutput(ns("grafico_dir_res"), height = "360px"))
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        bslib::card_header(tr("MQO vs. estimadores resistentes e robustos", "OLS vs. resistant and robust estimators")),
        bslib::card_body(
          shiny::uiOutput(ns("tabela_robustas_res")),
          shiny::uiOutput(ns("nota_log_res"))
        )
      ),
      bslib::card(
        bslib::card_header(tr("Maiores distâncias de Cook na amostra", "Top Cook's distances in the sample")),
        bslib::card_body(shiny::uiOutput(ns("tabela_influentes_res")))
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(texto_residuos_reg())
      ),
      cartao_cuidados(tr("Cuidados", "Watch out"), cuidados_residuos_reg())
    )
  )
}

mod_residuos_server <- function(id, modo, reg_reativa) {
  shiny::moduleServer(id, function(input, output, session) {
    base_z_res <- shiny::reactiveVal(gerar_base_reg())

    shiny::observeEvent(input$sortear_res, {
      base_z_res(gerar_base_reg())
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$fonte_res, {
      pr <- presets_residuos()[[input$fonte_res]]
      shiny::req(!is.null(pr))
      shiny::updateSelectInput(session, "forma_func", selected = pr$forma_padrao)
      if (input$fonte_res %in% c("mb_16_13_vento", "cb_12_4_poto_erro", "cb_12_4_poto_limpo", "sim_outlier")) {
        shiny::updateRadioButtons(session, "vis_dir_res", selected = "dispersao_rob")
      }
    }, ignoreInit = TRUE)

    dados_brutos_res <- shiny::reactive({
      shiny::req(input$fonte_res)
      pr <- presets_residuos()[[input$fonte_res]]
      shiny::req(!is.null(pr))

      if (isTRUE(pr$usa_aba1)) {
        reg1 <- reg_reativa()
        shiny::req(!is.null(reg1))
        list(
          df = reg1$df[, c("x", "y"), drop = FALSE],
          curto = reg1$rotulo_curto,
          eixo_x = reg1$eixo_x,
          eixo_y = reg1$eixo_y,
          sigma_huber = NULL
        )
      } else if (isTRUE(pr$simulado)) {
        n_uso <- if (identical(pr$cenario_sim, "outlier")) 45L else 60L
        df_s <- montar_df_simulado_reg(
          base_z = base_z_res(),
          n = n_uso,
          beta0 = 12,
          beta1 = 1.6,
          sigma_e = 3.2,
          cenario = pr$cenario_sim
        )
        list(
          df = df_s,
          curto = pr$curto,
          eixo_x = pr$eixo_x,
          eixo_y = pr$eixo_y,
          sigma_huber = NULL
        )
      } else {
        list(
          df = pr$df,
          curto = pr$curto,
          eixo_x = pr$eixo_x,
          eixo_y = pr$eixo_y,
          sigma_huber = pr$sigma_huber
        )
      }
    })

    estado_res <- shiny::reactive({
      db <- dados_brutos_res()
      shiny::req(input$forma_func)
      ff <- aplicar_forma_funcional(db$df, forma = input$forma_func, eixo_x = db$eixo_x, eixo_y = db$eixo_y)
      shiny::validate(shiny::need(ff$valido, ff$msg))

      sig_hub <- if (identical(ff$forma, "nivel_nivel")) db$sigma_huber else NULL
      reg <- calcular_mqo_completo(
        df = ff$df[, c("x", "y"), drop = FALSE],
        alpha = 0.05,
        beta0_h0 = 0,
        rotulo_curto = db$curto,
        eixo_x = ff$eixo_x,
        eixo_y = ff$eixo_y,
        digitos = 2L,
        sigma_huber = sig_hub
      )

      tipo <- input$tipo_res
      res_esc <- if (identical(tipo, "bruto")) {
        reg$df$residuo
      } else if (identical(tipo, "padronizado")) {
        reg$df$z_pad
      } else {
        reg$df$r_stud
      }

      rot_res <- if (identical(tipo, "bruto")) {
        tr("Resíduo bruto (y − y ajustado)", "Raw residual (y − fitted y)")
      } else if (identical(tipo, "padronizado")) {
        tr("Resíduo padronizado (e / DP residual)", "Standardized residual (e / residual SD)")
      } else {
        tr("Resíduo estudentizado", "Studentized residual")
      }

      list(
        reg = reg,
        ff = ff,
        tipo = tipo,
        res_esc = res_esc,
        rot_res = rot_res,
        qq = calcular_qq_tipo5(res_esc)
      )
    })

    output$nota_preset_res <- shiny::renderUI({
      pr <- presets_residuos()[[input$fonte_res]]
      shiny::req(!is.null(pr))
      shiny::p(class = "small text-muted mb-2", pr$nota)
    })

    output$vb_ajuste_res <- shiny::renderText({
      st <- estado_res()
      reg <- st$reg
      var_y_eq <- if (st$ff$forma %in% c("log_nivel", "log_log")) "ŷ*" else "ŷ"
      var_x_eq <- if (st$ff$forma %in% c("nivel_log", "log_log")) "ln(x)" else "x"
      fmt_eq_reta(reg$alpha_hat, reg$beta_hat, var_x = var_x_eq, var_y = var_y_eq, dig_a = 2, dig_b = 3)
    })

    output$vb_ajuste_res_sub <- shiny::renderText({
      st <- estado_res()
      reg <- st$reg
      sprintf(
        "R² = %s | Sₑ = %s | %s",
        fmt_pct(reg$r2, 1), fmt_num(reg$s_e, 3), st$ff$leitura_fn(reg$beta_hat)
      )
    })

    output$vb_het_res <- shiny::renderText({
      reg <- estado_res()$reg
      sprintf_p(
        tr("BP LM = %s (p = %s)", "BP LM = %s (p = %s)"),
        fmt_num(reg$lm_bp, 2), fmt_p_app(reg$p_lm_bp)
      )
    })

    output$vb_het_res_sub <- shiny::renderText({
      reg <- estado_res()$reg
      if (is.finite(reg$lm_wh)) {
        sprintf_p(
          tr("White LM = %s (p = %s) | F(BP) = %s", "White LM = %s (p = %s) | F(BP) = %s"),
          fmt_num(reg$lm_wh, 2), fmt_p_app(reg$p_lm_wh), fmt_num(reg$f_bp, 2)
        )
      } else {
        sprintf_p(tr("F de Breusch-Pagan = %s (p = %s)", "Breusch-Pagan F = %s (p = %s)"), fmt_num(reg$f_bp, 2), fmt_p_app(reg$p_f_bp))
      }
    })

    output$vb_cook_res <- shiny::renderText({
      reg <- estado_res()$reg
      idx <- which.max(reg$df$cook_d)
      sprintf(
        tr("Obs. #%d: D = %s", "Obs. #%d: D = %s"),
        reg$df$obs[idx], fmt_num(reg$df$cook_d[idx], 3)
      )
    })

    output$vb_cook_res_sub <- shiny::renderText({
      reg <- estado_res()$reg
      idx <- which.max(reg$df$cook_d)
      corte_h <- 6 / reg$n
      sprintf(
        tr("h = %s (corte 6/n = %s) | |r̂| = %s", "h = %s (cutoff 6/n = %s) | |r̂| = %s"),
        fmt_num(reg$df$h_ii[idx], 3), fmt_num(corte_h, 3), fmt_num(abs(reg$df$r_stud[idx]), 2)
      )
    })

    output$titulo_graf_dir_res <- shiny::renderText({
      vis <- input$vis_dir_res
      if (identical(vis, "influencia")) {
        tr("Alavancagem (h) vs. distância de Cook (D)", "Leverage (h) vs. Cook's distance (D)")
      } else if (identical(vis, "dispersao_rob")) {
        tr("Dispersão: MQO vs. retas resistentes e robustas", "Scatter: OLS vs. resistant and robust lines")
      } else {
        tr("Gráfico Q-Q normal dos resíduos (type = 5)", "Normal Q-Q plot of residuals (type = 5)")
      }
    })

    output$grafico_res_ajust <- shiny::renderPlot({
      st <- estado_res()
      reg <- st$reg
      p <- paleta_modo(modo())
      df_p <- reg$df
      df_p$res_plot <- st$res_esc

      idx_top <- which.max(abs(df_p$res_plot))
      df_top <- df_p[idx_top, , drop = FALSE]

      g <- ggplot2::ggplot(df_p, ggplot2::aes(x = ajustado, y = res_plot)) +
        ggplot2::geom_hline(yintercept = 0, colour = p$referencia, linetype = "dashed", linewidth = 0.95)

      if (!identical(st$tipo, "bruto")) {
        g <- g +
          ggplot2::geom_hline(yintercept = c(-2, 2), colour = p$apoio, linetype = "dotted", linewidth = 0.75) +
          ggplot2::geom_hline(yintercept = c(-3, 3), colour = p$secundario, linetype = "dotdash", linewidth = 0.65)
      }

      # Suavização local para destacar curvatura sem poluir
      if (reg$n >= 9L && length(unique(df_p$ajustado)) >= 5L) {
        ks <- stats::ksmooth(df_p$ajustado, df_p$res_plot, kernel = "normal", bandwidth = 0.55 * max(diff(range(df_p$ajustado)), 1e-4))
        df_ks <- data.frame(x = ks$x, y = ks$y)
        df_ks <- df_ks[is.finite(df_ks$y), , drop = FALSE]
        if (nrow(df_ks) > 3L) {
          g <- g + ggplot2::geom_line(
            data = df_ks,
            ggplot2::aes(x = x, y = y),
            inherit.aes = FALSE,
            colour = p$destaque,
            linewidth = 0.95,
            alpha = 0.85
          )
        }
      }

      g +
        ggplot2::geom_point(colour = p$texto, size = 2.4, alpha = 0.82) +
        ggplot2::geom_point(
          data = df_top,
          colour = p$destaque,
          size = 3.3
        ) +
        ggplot2::geom_text(
          data = df_top,
          ggplot2::aes(label = paste0("#", obs)),
          nudge_y = 0.07 * max(diff(range(df_p$res_plot)), 0.5),
          colour = p$texto,
          size = 3.6,
          fontface = "bold"
        ) +
        ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
        ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
        ggplot2::labs(
          title = sprintf(
            tr("Máx. |resíduo| na obs. #%d (%s)", "Max |residual| at obs. #%d (%s)"),
            df_top$obs, fmt_num(df_top$res_plot, 2)
          ),
          subtitle = tr("Nuvem sem arco nem funil indica linearidade e variância constante", "A featureless horizontal band supports linearity and constant variance"),
          x = tr("Valor ajustado pelo MQO", "OLS fitted value"),
          y = st$rot_res,
          caption = com_cores(
            if (identical(st$tipo, "bruto")) {
              tr("Tracejado {referencia}: zero. Curva {destaque_f}: tendência local dos resíduos.", "{Referencia} dashed: zero. {Destaque} curve: local residual trend.")
            } else {
              tr("Tracejado {referencia}: 0. Pontilhado {apoio}: ±2. Traço-ponto: ±3. Curva {destaque_f}: tendência local.", "{Referencia} dashed: 0. {Apoio} dotted: ±2. Dot-dash: ±3. {Destaque} curve: local trend.")
            },
            modo()
          )
        ) +
        tema_grafico(modo())
    }, alt = shiny::reactive({
      st <- estado_res()
      sprintf_p(
        tr(
          "Gráfico de resíduos contra valores ajustados (n = %d, R² = %s, Breusch-Pagan p = %s).",
          "Residuals versus fitted values plot (n = %d, R² = %s, Breusch-Pagan p = %s)."
        ),
        st$reg$n, fmt_pct(st$reg$r2, 1), fmt_p_app(st$reg$p_lm_bp)
      )
    }))

    output$grafico_dir_res <- shiny::renderPlot({
      st <- estado_res()
      reg <- st$reg
      p <- paleta_modo(modo())
      vis <- input$vis_dir_res

      if (identical(vis, "influencia")) {
        df_i <- reg$df
        corte_h <- 6 / reg$n
        corte_d <- 4 / reg$n
        ord_d <- order(df_i$cook_d, decreasing = TRUE)
        df_top <- df_i[ord_d[seq_len(min(2L, nrow(df_i)))], , drop = FALSE]

        ggplot2::ggplot(df_i, ggplot2::aes(x = h_ii, y = cook_d)) +
          ggplot2::geom_vline(xintercept = corte_h, colour = p$referencia, linetype = "dashed", linewidth = 0.9) +
          ggplot2::geom_hline(yintercept = corte_d, colour = p$apoio, linetype = "dotted", linewidth = 0.85) +
          ggplot2::geom_point(colour = p$texto, size = 2.4, alpha = 0.82) +
          ggplot2::geom_point(data = df_top, colour = p$destaque, size = 3.4) +
          ggplot2::geom_text(
            data = df_top,
            ggplot2::aes(label = paste0("#", obs)),
            nudge_y = 0.06 * max(max(df_i$cook_d), corte_d),
            colour = p$texto,
            size = 3.6,
            fontface = "bold"
          ) +
          ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          ggplot2::labs(
            title = sprintf(
              tr("Corte de alavancagem 3p/n = %s | 4/n = %s", "Leverage cutoff 3p/n = %s | 4/n = %s"),
              fmt_num(corte_h, 3), fmt_num(corte_d, 3)
            ),
            subtitle = sprintf(
              tr("Média de h = 2/n = %s; maior Cook na obs. #%d (D = %s)", "Average h = 2/n = %s; largest Cook's D at obs. #%d (D = %s)"),
              fmt_num(2 / reg$n, 3), df_top$obs[1L], fmt_num(df_top$cook_d[1L], 3)
            ),
            x = tr("Alavancagem (h)", "Leverage (h)"),
            y = tr("Distância de Cook (D)", "Cook's distance (D)"),
            caption = com_cores(
              tr(
                "Tracejado vertical {referencia}: h = 6/n. Pontilhado horizontal {apoio}: D = 4/n.",
                "{Referencia} vertical dashed: h = 6/n. {Apoio} horizontal dotted: D = 4/n."
              ),
              modo()
            )
          ) +
          tema_grafico(modo())
      } else if (identical(vis, "dispersao_rob")) {
        df_s <- reg$df
        idx_top <- which.max(df_s$cook_d)
        df_top <- df_s[idx_top, , drop = FALSE]

        rot_mqo <- tr("MQO (quadrados)", "OLS (squares)")
        rot_lad <- tr("LAD (desvio absoluto)", "LAD (least absolute)")
        rot_hub <- tr("Huber (k = 1,5)", "Huber (k = 1.5)")
        rot_mb <- tr("3 grupos (medianas)", "3-group (medians)")

        df_retas <- if (isTRUE(input$mostrar_robustas)) {
          data.frame(
            metodo = factor(c(rot_mqo, rot_hub, rot_lad, rot_mb), levels = c(rot_mqo, rot_hub, rot_lad, rot_mb)),
            a = c(reg$alpha_hat, reg$huber$a, reg$lad$a, reg$resistente$a0),
            b = c(reg$beta_hat, reg$huber$b, reg$lad$b, reg$resistente$b0),
            stringsAsFactors = FALSE
          )
        } else {
          data.frame(
            metodo = factor(rot_mqo, levels = rot_mqo),
            a = reg$alpha_hat,
            b = reg$beta_hat,
            stringsAsFactors = FALSE
          )
        }

        cores_r <- if (isTRUE(input$mostrar_robustas)) {
          c(p$destaque, p$referencia, p$apoio, p$linha)
        } else {
          p$destaque
        }
        tipos_r <- if (isTRUE(input$mostrar_robustas)) {
          c("solid", "dashed", "dotdash", "dotted")
        } else {
          "solid"
        }

        ggplot2::ggplot(df_s, ggplot2::aes(x = x, y = y)) +
          ggplot2::geom_point(colour = p$texto, size = 2.4, alpha = 0.8) +
          ggplot2::geom_point(data = df_top, colour = p$destaque, size = 3.5) +
          ggplot2::geom_text(
            data = df_top,
            ggplot2::aes(label = paste0("#", obs)),
            nudge_y = 0.055 * max(diff(range(df_s$y)), 0.5),
            colour = p$texto,
            size = 3.5,
            fontface = "bold"
          ) +
          ggplot2::geom_abline(
            data = df_retas,
            ggplot2::aes(intercept = a, slope = b, colour = metodo, linetype = metodo),
            linewidth = 1.08
          ) +
          ggplot2::scale_colour_manual(values = cores_r) +
          ggplot2::scale_linetype_manual(values = tipos_r) +
          ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          ggplot2::labs(
            title = sprintf(
              tr("Inclinações: MQO = %s | Huber = %s | LAD = %s", "Slopes: OLS = %s | Huber = %s | LAD = %s"),
              fmt_num(reg$beta_hat, 2), fmt_num(reg$huber$b, 2), fmt_num(reg$lad$b, 2)
            ),
            subtitle = sprintf(
              tr("Reta resistente de 3 grupos: inclinação = %s (obs. #%d destacada)", "3-group resistant line: slope = %s (obs. #%d highlighted)"),
              fmt_num(reg$resistente$b0, 2), df_top$obs
            ),
            x = reg$eixo_x,
            y = reg$eixo_y,
            colour = NULL,
            linetype = NULL
          ) +
          tema_grafico(modo()) +
          ggplot2::theme(legend.position = "top")
      } else {
        qq <- st$qq
        df_q <- qq$df
        idx_ext <- which.max(abs(df_q$observado))
        df_ext <- df_q[idx_ext, , drop = FALSE]

        ggplot2::ggplot(df_q, ggplot2::aes(x = teorico, y = observado)) +
          ggplot2::geom_abline(
            intercept = qq$intercepto,
            slope = qq$inclinacao,
            colour = p$referencia,
            linetype = "dashed",
            linewidth = 0.95
          ) +
          ggplot2::geom_point(colour = p$destaque, size = 2.45, alpha = 0.85) +
          ggplot2::geom_text(
            data = df_ext,
            ggplot2::aes(label = paste0("#", obs)),
            nudge_y = 0.06 * max(diff(range(df_q$observado)), 0.5),
            colour = p$texto,
            size = 3.5,
            fontface = "bold"
          ) +
          ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          ggplot2::labs(
            title = tr("Quantis observados vs. quantis da N(0, 1)", "Observed quantiles vs. N(0, 1) quantiles"),
            subtitle = tr("Posições empíricas p = (i − 0,5) / n e reta pelos quartis Q1 e Q3", "Empirical plotting positions p = (i − 0.5) / n and Q1–Q3 reference line"),
            x = tr("Quantis teóricos normais", "Theoretical normal quantiles"),
            y = st$rot_res,
            caption = com_cores(
              tr(
                "Pontos {destaque_pl} alinhados ao tracejado {referencia} indicam erros aproximadamente normais.",
                "{Destaque} points aligned with the {referencia} dashed line support approximate normality."
              ),
              modo()
            )
          ) +
          tema_grafico(modo())
      }
    }, alt = shiny::reactive({
      st <- estado_res()
      reg <- st$reg
      sprintf(
        tr(
          "Painel diagnóstico direito (n = %d): inclinação MQO = %s, Huber = %s, LAD = %s, máx Cook = %s.",
          "Right diagnostic panel (n = %d): OLS slope = %s, Huber = %s, LAD = %s, max Cook's D = %s."
        ),
        reg$n,
        fmt_num(reg$beta_hat, 2),
        fmt_num(reg$huber$b, 2),
        fmt_num(reg$lad$b, 2),
        fmt_num(max(reg$df$cook_d), 3)
      )
    }))

    output$tabela_robustas_res <- shiny::renderUI({
      reg <- estado_res()$reg
      x <- reg$df$x
      y <- reg$df$y

      calc_sae <- \(a, b) sum(abs(y - (a + b * x)))
      calc_sq <- \(a, b) sum((y - (a + b * x))^2)

      df_r <- data.frame(
        Metodo = c(
          tr("MQO (mínimos quadrados, ruptura 0%)", "OLS (least squares, 0% breakdown)"),
          tr("M-estimador de Huber (k = 1,5·σ̂, eficiência ≈ 0,96)", "Huber M-estimator (k = 1.5·σ̂, efficiency ≈ 0.96)"),
          tr("LAD / mediana L₁ (ruptura 50%, ARE 64%)", "LAD / L₁ median (50% breakdown, 64% ARE)"),
          tr("Resistente de 3 grupos (medianas M&B)", "3-group median resistant line (M&B)")
        ),
        Equacao = c(
          fmt_eq_reta(reg$alpha_hat, reg$beta_hat, dig_a = 2, dig_b = 3),
          fmt_eq_reta(reg$huber$a, reg$huber$b, dig_a = 2, dig_b = 3),
          fmt_eq_reta(reg$lad$a, reg$lad$b, dig_a = 2, dig_b = 3),
          fmt_eq_reta(reg$resistente$a0, reg$resistente$b0, dig_a = 2, dig_b = 3)
        ),
        SAE = c(
          fmt_num(calc_sae(reg$alpha_hat, reg$beta_hat), 2),
          fmt_num(calc_sae(reg$huber$a, reg$huber$b), 2),
          fmt_num(reg$lad$sae, 2),
          fmt_num(calc_sae(reg$resistente$a0, reg$resistente$b0), 2)
        ),
        SQ = c(
          fmt_num(reg$sq_res, 2),
          fmt_num(calc_sq(reg$huber$a, reg$huber$b), 2),
          fmt_num(calc_sq(reg$lad$a, reg$lad$b), 2),
          fmt_num(calc_sq(reg$resistente$a0, reg$resistente$b0), 2)
        ),
        stringsAsFactors = FALSE
      )
      names(df_r) <- c(
        tr("Estimador", "Estimator"),
        tr("Reta ajustada", "Fitted line"),
        tr("Σ|yᵢ − ŷᵢ|", "Σ|yᵢ − ŷᵢ|"),
        tr("Σ(yᵢ − ŷᵢ)²", "Σ(yᵢ − ŷᵢ)²")
      )
      tabela_html(df_r, classes = c("", "leitura", "num", "num"))
    })

    output$nota_log_res <- shiny::renderUI({
      st <- estado_res()
      reg <- st$reg
      if (identical(st$ff$forma, "log_nivel")) {
        ic_exp_a <- exp(reg$ic_alpha)
        shiny::p(
          class = "small text-muted mt-2 mb-0",
          sprintf(
            tr(
              "Reversão exponencial (Y = α·e^(βX), α* = ln α): α̂ = e^(%s) = %s, com IC 95%% de α em %s (fator de correção normal para E[Y|X]: exp(Sₑ²/2) = %s).",
              "Exponential back-transform (Y = α·e^(βX), α* = ln α): α̂ = e^(%s) = %s, with 95%% CI for α in %s (normal smearing factor for E[Y|X]: exp(Sₑ²/2) = %s)."
            ),
            fmt_num(reg$alpha_hat, 3),
            fmt_num(exp(reg$alpha_hat), 2),
            fmt_ic(ic_exp_a[1L], ic_exp_a[2L], 2),
            fmt_num(exp((reg$s_e^2) / 2), 4)
          )
        )
      } else {
        NULL
      }
    })

    output$tabela_influentes_res <- shiny::renderUI({
      reg <- estado_res()$reg
      ord <- order(reg$df$cook_d, decreasing = TRUE)
      top <- reg$df[ord[seq_len(min(4L, nrow(reg$df)))], , drop = FALSE]

      df_t <- data.frame(
        Obs = paste0("#", top$obs),
        X = fmt_num(top$x, 2),
        Y = fmt_num(top$y, 2),
        r_stud = fmt_num(top$r_stud, 2),
        h_ii = fmt_num(top$h_ii, 3),
        cook = fmt_num(top$cook_d, 3),
        stringsAsFactors = FALSE
      )
      names(df_t) <- c(
        tr("Obs.", "Obs."),
        "X",
        "Y",
        "r̂ᵢ",
        "hᵢᵢ",
        tr("Cook Dᵢ", "Cook's Dᵢ")
      )
      tabela_html(df_t, classes = c("", "num", "num", "num", "num", "num"))
    })
  })
}
