# =============================================================================
# Script:  mod_decomposicao_anova.R (Aba 1: Decomposição das somas de quadrados e F)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-14
#
# Entrada:
#   - Preset dos livros ou simulação com matriz padronizada reutilizável, nível α
#     e escolha de visualização
# Saída:
#   - Value boxes, gráficos (box plots com médias, ICs vs. predição ou curva F),
#     tabela completa de ANOVA, resumo por grupo com regressão dummy equivalente
#     e cartões Entenda e Cuidados
# =============================================================================

mod_decomposicao_anova_ui <- function(id) {
  ns <- shiny::NS(id)
  pr_lista <- presets_anova()
  escolhas_pr <- stats::setNames(names(pr_lista), purrr::map_chr(pr_lista, "rotulo"))

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 340,
      shiny::selectInput(
        ns("preset_an"),
        tr("Exemplo dos livros ou simulação", "Textbook example or simulation"),
        choices = escolhas_pr,
        selected = "mb_15_1_idade"
      ),
      shiny::uiOutput(ns("nota_preset_an")),
      shiny::conditionalPanel(
        condition = "input.preset_an == 'sim_normal'",
        ns = ns,
        shiny::sliderInput(
          ns("k_grp"),
          tr("Número de grupos I", "Number of groups I"),
          min = 2, max = 5, value = 3, step = 1
        ),
        shiny::sliderInput(
          ns("sep_m"),
          tr("Separação Δ entre médias vizinhas", "Separation Δ between adjacent means"),
          min = 0, max = 8, value = 3, step = 0.5
        ),
        shiny::sliderInput(
          ns("sd_d"),
          tr("Desvio padrão dentro dos grupos (σₑ)", "Within-group standard deviation (σₑ)"),
          min = 1, max = 12, value = 4, step = 0.5
        ),
        shiny::sliderInput(
          ns("n_grp"),
          tr("Tamanho por grupo (nᵢ)", "Sample size per group (nᵢ)"),
          min = 4, max = 40, value = 15, step = 1
        ),
        shiny::actionButton(
          ns("sortear"),
          tr("Sortear novas amostras", "Draw new samples"),
          class = "btn-sm btn-primary mb-2"
        )
      ),
      shiny::sliderInput(
        ns("alpha_an"),
        tr("Nível de significância α", "Significance level α"),
        min = 0.01, max = 0.10, value = 0.05, step = 0.01
      ),
      shiny::radioButtons(
        ns("vis_an"),
        tr("Visualização", "Plot view"),
        choices = stats::setNames(
          c("grupos", "ics", "curva_f"),
          c(
            tr("Box plots e médias por grupo", "Box plots and group means"),
            tr("ICs das médias μᵢ vs. predição", "Mean CIs μᵢ vs. prediction"),
            tr("Curva F(I − 1, N − I) e região crítica", "F(I − 1, N − I) curve and critical region")
          )
        ),
        selected = "grupos"
      )
    ),
    bslib::layout_columns(
      fill = FALSE,
      bslib::value_box(
        title = tr("Estatística F (QMEntre / QMDentro)", "F statistic (MSBetween / MSWithin)"),
        value = shiny::textOutput(ns("vb_f_an")),
        shiny::textOutput(ns("vb_f_an_sub")),
        theme = "primary"
      ),
      bslib::value_box(
        title = tr("Variação explicada (R² = SQEntre / SQTotal)", "Explained variation (R² = SSBetween / SSTotal)"),
        value = shiny::textOutput(ns("vb_r2_an")),
        shiny::textOutput(ns("vb_r2_an_sub")),
        theme = "info"
      ),
      bslib::value_box(
        title = shiny::textOutput(ns("vb_dec_an_titulo")),
        value = shiny::textOutput(ns("vb_dec_an")),
        shiny::textOutput(ns("vb_dec_an_sub")),
        theme = NULL
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(shiny::textOutput(ns("titulo_graf_an"))),
        bslib::card_body(shiny::plotOutput(ns("grafico_anova"), height = "370px"))
      ),
      bslib::card(
        bslib::card_header(tr("Tabela de ANOVA e médias por grupo", "ANOVA table and group summary")),
        bslib::card_body(
          shiny::uiOutput(ns("tabela_anova")),
          shiny::hr(),
          shiny::uiOutput(ns("tabela_grupos")),
          shiny::hr(),
          shiny::uiOutput(ns("resumo_r2"))
        )
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(texto_decomposicao_anova())
      ),
      cartao_cuidados(tr("Cuidados", "Watch out"), cuidados_decomposicao_anova())
    )
  )
}

mod_decomposicao_anova_server <- function(id, modo, anova_reativa) {
  shiny::moduleServer(id, function(input, output, session) {
    base_z <- shiny::reactiveVal(gerar_base_anova())

    shiny::observeEvent(input$sortear, {
      base_z(gerar_base_anova())
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$preset_an, {
      pr <- presets_anova()[[input$preset_an]]
      if (!is.null(pr) && is.finite(pr$alpha)) {
        shiny::updateSliderInput(session, "alpha_an", value = pr$alpha)
      }
    }, ignoreInit = TRUE)

    k_grp_d <- shiny::reactive(input$k_grp) |> shiny::debounce(200)
    sep_m_d <- shiny::reactive(input$sep_m) |> shiny::debounce(200)
    sd_d_d <- shiny::reactive(input$sd_d) |> shiny::debounce(200)
    n_grp_d <- shiny::reactive(input$n_grp) |> shiny::debounce(200)
    alpha_d <- shiny::reactive(input$alpha_an) |> shiny::debounce(200)

    res <- shiny::reactive({
      shiny::req(input$preset_an, is.finite(alpha_d()))
      pr <- presets_anova()[[input$preset_an]]
      shiny::req(!is.null(pr))

      if (isTRUE(pr$simulado)) {
        shiny::req(is.finite(k_grp_d()), is.finite(n_grp_d()), is.finite(sep_m_d()), is.finite(sd_d_d()))
        df_uso <- montar_df_simulado_anova(
          base_z = base_z(),
          k_grupos = k_grp_d(),
          n_grupo = n_grp_d(),
          sep_medias = sep_m_d(),
          sd_dentro = sd_d_d()
        )
        rot_curto <- sprintf(
          tr("Simulação normal (I = %d, nᵢ = %d, Δ = %s, σₑ = %s)", "Normal simulation (I = %d, nᵢ = %d, Δ = %s, σₑ = %s)"),
          as.integer(k_grp_d()), as.integer(n_grp_d()), fmt_num(sep_m_d(), 1), fmt_num(sd_d_d(), 1)
        )
      } else {
        df_uso <- pr$df
        rot_curto <- pr$curto
      }

      calcular_anova_um_fator(
        df = df_uso,
        alpha = alpha_d(),
        rotulo_curto = rot_curto,
        eixo_x = pr$eixo_x,
        eixo_y = pr$eixo_y,
        digitos = pr$digitos
      )
    })

    shiny::observe({
      anova_reativa(res())
    })

    output$nota_preset_an <- shiny::renderUI({
      pr <- presets_anova()[[input$preset_an]]
      shiny::req(!is.null(pr))
      shiny::p(class = "small text-muted mb-2", pr$nota)
    })

    output$vb_f_an <- shiny::renderText({
      fmt_num(res()$f_val, 2)
    })

    output$vb_f_an_sub <- shiny::renderText({
      an <- res()
      base_txt <- sprintf(
        tr("gl = (%d, %d) | Sₑ = %s", "df = (%d, %d) | Sₑ = %s"),
        an$gl_ent, an$gl_den, fmt_num(an$se, 2)
      )
      if (an$k == 2L && is.finite(an$t_dois)) {
        paste0(base_txt, sprintf(" | |t| = %s (t² = F)", fmt_num(abs(an$t_dois), 2)))
      } else {
        base_txt
      }
    })

    output$vb_r2_an <- shiny::renderText({
      fmt_pct(res()$r2, 1)
    })

    output$vb_r2_an_sub <- shiny::renderText({
      an <- res()
      sprintf(
        tr("SQEntre = %s | SQTotal = %s", "SSBetween = %s | SSTotal = %s"),
        fmt_num(an$sq_ent, 2), fmt_num(an$sq_tot, 2)
      )
    })

    output$vb_dec_an_titulo <- shiny::renderText({
      sprintf(tr("Decisão (α = %s)", "Decision (α = %s)"), fmt_pct(res()$alpha, 0))
    })

    output$vb_dec_an <- shiny::renderText({
      if (res()$rejeita) tr("Rejeitar H₀", "Reject H₀") else tr("Não rejeitar H₀", "Do not reject H₀")
    })

    output$vb_dec_an_sub <- shiny::renderText({
      an <- res()
      sprintf_p(
        tr("valor-p = %s | F crít. = %s", "p-value = %s | F crit. = %s"),
        fmt_p_app(an$p_val), fmt_num(an$f_crit, 2)
      )
    })

    output$titulo_graf_an <- shiny::renderText({
      vis <- input$vis_an
      if (identical(vis, "ics")) {
        sprintf(
          tr("ICs de %s para μᵢ vs. intervalos de predição individual", "%s CIs for μᵢ vs. individual prediction intervals"),
          fmt_pct(1 - res()$alpha, 0)
        )
      } else if (identical(vis, "curva_f")) {
        tr("Distribuição F(I − 1, N − I) sob H₀ e cauda direita", "Null F(I − 1, N − I) distribution and right-tail p-value")
      } else {
        tr("Variação entre médias de grupo vs. dispersão dentro dos grupos", "Between-group mean variation vs. within-group spread")
      }
    })

    output$grafico_anova <- shiny::renderPlot({
      an <- res()
      p <- paleta_modo(modo())
      vis <- input$vis_an

      if (identical(vis, "ics")) {
        rg <- an$resumo_grupos
        rot_ic <- sprintf(tr("IC %s para média", "%s CI for mean"), fmt_pct(1 - an$alpha, 0))
        rot_ip <- sprintf(tr("IP %s nova obs.", "%s PI new obs."), fmt_pct(1 - an$alpha, 0))
        df_int <- data.frame(
          grupo = rep(rg$grupo, 2L),
          media = rep(rg$media, 2L),
          inf = c(rg$ip_inf, rg$ic_inf),
          sup = c(rg$ip_sup, rg$ic_sup),
          tipo = factor(c(rep(rot_ip, nrow(rg)), rep(rot_ic, nrow(rg))), levels = c(rot_ic, rot_ip)),
          stringsAsFactors = FALSE
        )

        ggplot2::ggplot(df_int, ggplot2::aes(x = grupo, y = media, colour = tipo)) +
          ggplot2::geom_hline(yintercept = an$media_geral, colour = p$referencia, linetype = "dashed", linewidth = 0.9) +
          ggplot2::geom_errorbar(
            ggplot2::aes(ymin = inf, ymax = sup),
            width = 0.22,
            linewidth = 1.0,
            position = ggplot2::position_dodge(width = 0.36)
          ) +
          ggplot2::geom_point(size = 3.0, position = ggplot2::position_dodge(width = 0.36)) +
          ggplot2::scale_colour_manual(values = c(p$destaque, p$apoio)) +
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          ggplot2::labs(
            title = sprintf_p(
              tr("DP residual = %s (gl = %d) | F = %s (valor-p = %s)", "Residual SD = %s (df = %d) | F = %s (p-value = %s)"),
              fmt_num(an$se, 2), an$gl_den, fmt_num(an$f_val, 2), fmt_p_app(an$p_val)
            ),
            x = an$eixo_x,
            y = an$eixo_y,
            colour = NULL,
            caption = com_cores(
              tr(
                "Tracejado {referencia}: média global. Barras usam DP residual combinado (gl = N − I).",
                "{Referencia} dashed line: grand mean. Bars use pooled residual SD (df = N − I)."
              ),
              modo()
            )
          ) +
          tema_grafico(modo()) +
          ggplot2::theme(legend.position = "top")
      } else if (identical(vis, "curva_f")) {
        x_max <- max(stats::qf(0.995, an$gl_ent, an$gl_den), min(an$f_val * 1.18, 35), an$f_crit * 1.45, 4)
        xs <- seq(0.01, x_max, length.out = 500L)
        df_c <- data.frame(x = xs, dens = stats::df(xs, df1 = an$gl_ent, df2 = an$gl_den))
        df_rc <- df_c[df_c$x >= an$f_crit, , drop = FALSE]
        f_plot <- min(an$f_val, x_max * 0.985)

        ggplot2::ggplot(df_c, ggplot2::aes(x = x, y = dens)) +
          ggplot2::geom_area(data = df_rc, fill = p$referencia, alpha = 0.32) +
          ggplot2::geom_line(colour = p$linha, linewidth = 0.95) +
          ggplot2::geom_vline(xintercept = an$f_crit, colour = p$referencia, linetype = "dashed", linewidth = 0.95) +
          ggplot2::geom_vline(xintercept = f_plot, colour = p$destaque, linewidth = 1.15) +
          ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          ggplot2::labs(
            title = sprintf_p(
              tr("F obs. = %s | F crít. = %s | valor-p = %s", "Observed F = %s | F crit. = %s | p-value = %s"),
              fmt_num(an$f_val, 2), fmt_num(an$f_crit, 2), fmt_p_app(an$p_val)
            ),
            subtitle = if (an$f_val > x_max * 0.985) {
              tr("Linha encostada à direita: F observado excede a janela exibida", "Right-edge line: observed F exceeds the displayed x-axis range")
            } else {
              NULL
            },
            x = sprintf("F(%d, %d)", an$gl_ent, an$gl_den),
            y = tr("Densidade", "Density"),
            caption = com_cores(
              tr(
                "Linha cheia {destaque_f}: F observado. Tracejado e área {referencia_pl}: região crítica (α).",
                "Solid {destaque} line: observed F. Dashed line and {referencia} area: critical region (α)."
              ),
              modo()
            )
          ) +
          tema_grafico(modo())
      } else {
        cores_g <- cores_viridis(an$k, modo())
        df_pts <- an$df
        df_pts$x_num <- as.numeric(df_pts$grupo) + jitter_deterministico(df_pts$grupo, amplitude = 0.13)
        df_med <- data.frame(
          grupo = an$resumo_grupos$grupo,
          x_num = seq_len(an$k),
          media = an$resumo_grupos$media
        )

        ggplot2::ggplot(an$df, ggplot2::aes(x = grupo, y = y, fill = grupo)) +
          ggplot2::geom_boxplot(alpha = 0.62, width = 0.48, outlier.shape = NA, colour = p$linha) +
          ggplot2::geom_point(
            data = df_pts,
            ggplot2::aes(x = x_num, y = y),
            inherit.aes = FALSE,
            alpha = 0.65,
            size = 1.75,
            colour = p$texto
          ) +
          ggplot2::geom_hline(yintercept = an$media_geral, colour = p$referencia, linetype = "dashed", linewidth = 0.95) +
          ggplot2::geom_point(
            data = df_med,
            ggplot2::aes(x = x_num, y = media),
            inherit.aes = FALSE,
            shape = 23,
            size = 3.3,
            stroke = 1.0,
            fill = p$referencia,
            colour = p$fundo
          ) +
          ggplot2::scale_fill_manual(values = cores_g) +
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          ggplot2::labs(
            title = sprintf_p(
              tr("F = %s | valor-p = %s | R² = %s", "F = %s | p-value = %s | R² = %s"),
              fmt_num(an$f_val, 2), fmt_p_app(an$p_val), fmt_pct(an$r2, 1)
            ),
            x = an$eixo_x,
            y = an$eixo_y,
            caption = com_cores(
              tr(
                "Losangos e tracejado {referencia_pl}: médias dos grupos e média global. Quartis do box plot: quantile(type = 7).",
                "{Referencia} diamonds and dashed line: group means and grand mean. Box plot quartiles: quantile(type = 7)."
              ),
              modo()
            )
          ) +
          tema_grafico(modo())
      }
    }, alt = shiny::reactive({
      an <- res()
      sprintf_p(
        tr(
          "Gráfico da ANOVA com %d grupos e N = %d: F = %s, valor-p = %s e R² = %s.",
          "ANOVA plot with %d groups and N = %d: F = %s, p-value = %s and R² = %s."
        ),
        an$k, an$n_tot, fmt_num(an$f_val, 2), fmt_p_app(an$p_val), fmt_pct(an$r2, 1)
      )
    }))

    output$tabela_anova <- shiny::renderUI({
      an <- res()
      df <- data.frame(
        Fonte = c(
          tr("Entre grupos", "Between groups"),
          tr("Dentro (resíduo)", "Within (residual)"),
          tr("Total", "Total")
        ),
        GL = c(as.character(an$gl_ent), as.character(an$gl_den), as.character(an$gl_tot)),
        SQ = c(fmt_num(an$sq_ent, 2), fmt_num(an$sq_den, 2), fmt_num(an$sq_tot, 2)),
        QM = c(fmt_num(an$qm_ent, 2), fmt_num(an$qm_den, 2), fmt_num(an$qm_tot, 2)),
        Fval = c(fmt_num(an$f_val, 2), "—", "—"),
        Pval = c(fmt_p_app(an$p_val), "—", "—"),
        stringsAsFactors = FALSE
      )
      names(df) <- c(
        tr("Fonte", "Source"),
        tr("gl", "df"),
        tr("SQ", "SS"),
        tr("QM", "MS"),
        "F",
        tr("valor-p", "p-value")
      )
      tabela_html(df, c("", "num", "num", "num", "num", "num"))
    })

    output$tabela_grupos <- shiny::renderUI({
      an <- res()
      rg <- an$resumo_grupos
      rot_ic <- sprintf(tr("IC %s (μᵢ)", "%s CI (μᵢ)"), fmt_pct(1 - an$alpha, 0))
      df_g <- data.frame(
        Grupo = as.character(rg$grupo),
        N = as.character(rg$n),
        Media = fmt_num(rg$media, an$digitos),
        Efeito = fmt_num(rg$efeito, an$digitos),
        DP = fmt_num(rg$dp, an$digitos),
        IC = purrr::map2_chr(rg$ic_inf, rg$ic_sup, \(a, b) fmt_ic(a, b, an$digitos)),
        stringsAsFactors = FALSE
      )
      names(df_g) <- c(
        tr("Grupo", "Group"),
        "nᵢ",
        "ȳᵢ",
        "α̂ᵢ = ȳᵢ − ȳ",
        "Sᵢ",
        rot_ic
      )
      tabela_html(df_g, c("", "num", "num", "num", "num", "num"))
    })

    output$resumo_r2 <- shiny::renderUI({
      an <- res()
      termos_reg <- paste(
        purrr::map2_chr(
          an$reg_betas,
          an$reg_nomes,
          \(b, nm) sprintf("%s %s·I(%s)", if (b >= 0) "+" else "−", fmt_num(abs(b), 2), nm)
        ),
        collapse = " "
      )
      shiny::tagList(
        shiny::p(class = "small mb-1", sprintf(
          tr(
            "Média global ȳ = %s | S total = %s → Sₑ residual = %s | R² = 1 − var̄/var = %s (%s).",
            "Grand mean ȳ = %s | Total S = %s → residual Sₑ = %s | R² = 1 − var̄/var = %s (%s)."
          ),
          fmt_num(an$media_geral, 2), fmt_num(an$s_tot, 2), fmt_num(an$se, 2),
          fmt_num(an$r2, 4), fmt_pct(an$r2, 1)
        )),
        shiny::p(class = "small text-muted mb-0", sprintf(
          tr(
            "Regressão dummy equivalente (referência = %s, Agresti e Finlay, seção 12.3): ŷ = %s %s.",
            "Equivalent dummy regression (reference = %s, Agresti & Finlay, section 12.3): ŷ = %s %s."
          ),
          an$reg_ref, fmt_num(an$reg_intercepto, 2), termos_reg
        ))
      )
    })
  })
}
