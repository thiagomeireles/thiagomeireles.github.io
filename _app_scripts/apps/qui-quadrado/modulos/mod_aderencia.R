# =============================================================================
# Script:  mod_aderencia.R (Aba 1: Teste qui-quadrado de aderência)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-08
#
# Entrada:
#   - Exemplo dos livros (M&B Exs. 14.1, 14.4 e 14.5) ou sorteio multinomial de
#     dado (honesto/viciado), nº de parâmetros estimados m e nível α
# Saída:
#   - Value boxes, gráfico de barras (O vs. E) ou curva χ²(gl), tabela de
#     contribuições (Oᵢ − Eᵢ)²/Eᵢ e cartões Entenda e Cuidados
# =============================================================================

mod_aderencia_ui <- function(id) {
  ns <- shiny::NS(id)
  pr_lista <- presets_aderencia()
  escolhas_pr <- stats::setNames(names(pr_lista), purrr::map_chr(pr_lista, "rotulo"))

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 340,
      shiny::selectInput(
        ns("preset_ad"),
        tr("Exemplo dos livros ou simulação", "Textbook example or simulation"),
        choices = escolhas_pr,
        selected = "mb_14_1"
      ),
      shiny::uiOutput(ns("nota_preset_ad")),
      shiny::conditionalPanel(
        condition = "input.preset_ad == 'sim_honesto' || input.preset_ad == 'sim_viciado'",
        ns = ns,
        shiny::sliderInput(
          ns("n_lanc"),
          tr("Número de lançamentos n", "Number of rolls n"),
          min = 18, max = 300, value = 120, step = 6, sep = sep_milhar()
        ),
        shiny::actionButton(
          ns("sortear"),
          tr("Lançar dado n vezes", "Roll die n times"),
          class = "btn-sm btn-primary mb-2"
        )
      ),
      shiny::sliderInput(
        ns("n_par_est"),
        tr("Parâmetros estimados m (gl = k − 1 − m)", "Estimated parameters m (df = k − 1 − m)"),
        min = 0, max = 2, value = 0, step = 1
      ),
      shiny::sliderInput(
        ns("alpha_ad"),
        tr("Nível de significância α", "Significance level α"),
        min = 0.01, max = 0.10, value = 0.05, step = 0.01
      ),
      shiny::radioButtons(
        ns("vis_ad"),
        tr("Visualização", "Plot view"),
        choices = stats::setNames(
          c("barras", "curva"),
          c(
            tr("Observado vs. esperado", "Observed vs. expected"),
            tr("Curva χ²(gl) e região crítica", "χ²(df) curve and critical region")
          )
        ),
        selected = "barras"
      )
    ),
    bslib::layout_columns(
      fill = FALSE,
      bslib::value_box(
        title = tr("Qui-quadrado de Pearson (χ²)", "Pearson chi-squared (χ²)"),
        value = shiny::textOutput(ns("vb_chi2_ad")),
        shiny::textOutput(ns("vb_chi2_ad_sub")),
        theme = "primary"
      ),
      bslib::value_box(
        title = tr("Graus de liberdade (gl = k − 1 − m)", "Degrees of freedom (df = k − 1 − m)"),
        value = shiny::textOutput(ns("vb_gl_ad")),
        shiny::textOutput(ns("vb_gl_ad_sub")),
        theme = "info"
      ),
      bslib::value_box(
        title = shiny::textOutput(ns("vb_dec_ad_titulo")),
        value = shiny::textOutput(ns("vb_dec_ad")),
        shiny::textOutput(ns("vb_dec_ad_sub")),
        theme = NULL
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(shiny::textOutput(ns("titulo_graf_ad"))),
        bslib::card_body(shiny::plotOutput(ns("grafico_ad"), height = "360px"))
      ),
      bslib::card(
        bslib::card_header(tr("Decomposição por categoria", "Category-by-category breakdown")),
        bslib::card_body(
          shiny::uiOutput(ns("tabela_ad")),
          shiny::hr(),
          shiny::uiOutput(ns("leitura_ad"))
        )
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(texto_aderencia())
      ),
      cartao_cuidados(tr("Cuidados", "Watch out"), cuidados_aderencia())
    )
  )
}

mod_aderencia_server <- function(id, modo = shiny::reactive("light")) {
  shiny::moduleServer(id, function(input, output, session) {
    n_lanc_d <- shiny::reactive(input$n_lanc) |> shiny::debounce(200)

    shiny::observeEvent(input$preset_ad, {
      pr <- presets_aderencia()[[input$preset_ad]]
      if (is.null(pr)) return()
      shiny::updateSliderInput(session, "n_par_est", value = pr$n_par_est)
      shiny::updateSliderInput(session, "alpha_ad", value = pr$alpha)
    }, ignoreInit = TRUE)

    obs_sim <- shiny::reactive({
      input$sortear
      pr <- presets_aderencia()[[input$preset_ad]]
      shiny::req(!is.null(pr), isTRUE(pr$simulado), is.finite(n_lanc_d()))
      sortear_aderencia_dado(n = n_lanc_d(), cenario = pr$cenario)
    })

    res <- shiny::reactive({
      shiny::req(input$preset_ad, is.finite(input$n_par_est), is.finite(input$alpha_ad))
      pr <- presets_aderencia()[[input$preset_ad]]
      shiny::req(!is.null(pr))
      o_uso <- if (isTRUE(pr$simulado)) obs_sim() else pr$o
      calcular_aderencia(
        o_vec = o_uso,
        p0_vec = pr$p0,
        n_par_est = input$n_par_est,
        alpha = input$alpha_ad,
        categorias = pr$categorias
      )
    })

    output$nota_preset_ad <- shiny::renderUI({
      pr <- presets_aderencia()[[input$preset_ad]]
      shiny::req(!is.null(pr))
      shiny::p(class = "small text-muted mb-2", pr$nota)
    })

    output$vb_chi2_ad <- shiny::renderText({
      fmt_num(res()$chi2, 2)
    })

    output$vb_chi2_ad_sub <- shiny::renderText({
      r <- res()
      sprintf_p("G² = %s | n = %s", fmt_num(r$g2, 2), fmt_num(r$n, 0))
    })

    output$vb_gl_ad <- shiny::renderText({
      r <- res()
      sprintf_p("%d (k = %d, m = %d)", r$gl, r$k, r$n_par_est)
    })

    output$vb_gl_ad_sub <- shiny::renderText({
      r <- res()
      sprintf_p(
        tr("χ² crít. = %s | menor Eᵢ = %s", "χ² crit. = %s | min Eᵢ = %s"),
        fmt_num(r$crit, 2), fmt_num(r$min_e, 1)
      )
    })

    output$vb_dec_ad_titulo <- shiny::renderText({
      sprintf_p(tr("Decisão (α = %s)", "Decision (α = %s)"), fmt_pct(input$alpha_ad, 0))
    })

    output$vb_dec_ad <- shiny::renderText({
      if (res()$rejeita) tr("Rejeitar H₀", "Reject H₀") else tr("Não rejeitar H₀", "Do not reject H₀")
    })

    output$vb_dec_ad_sub <- shiny::renderText({
      sprintf_p(tr("valor-p = %s", "p-value = %s"), fmt_p_app(res()$valor_p))
    })

    output$titulo_graf_ad <- shiny::renderText({
      if (identical(input$vis_ad, "curva")) {
        tr("Distribuição χ² sob H₀, ponto crítico e valor-p", "Null χ² distribution, critical value and p-value")
      } else {
        tr("Frequências observadas (Oᵢ) vs. esperadas (Eᵢ)", "Observed (Oᵢ) vs. expected (Eᵢ) frequencies")
      }
    })

    output$grafico_ad <- shiny::renderPlot({
      r <- res()
      pr <- presets_aderencia()[[input$preset_ad]]
      p <- paleta_modo(modo())

      if (identical(input$vis_ad, "curva")) {
        x_max <- max(r$crit * 1.45, r$chi2 * 1.25, r$gl + 4 * sqrt(2 * r$gl), 8)
        xs <- seq(0.001, x_max, length.out = 400L)
        df_c <- data.frame(x = xs, dens = stats::dchisq(xs, df = r$gl), stringsAsFactors = FALSE)
        df_p <- df_c[df_c$x >= r$chi2, , drop = FALSE]

        return(
          ggplot2::ggplot(df_c, ggplot2::aes(x = x, y = dens)) +
            ggplot2::geom_area(
              data = df_p,
              fill = p$destaque,
              alpha = 0.35
            ) +
            ggplot2::geom_line(colour = p$linha, linewidth = 1.0) +
            ggplot2::geom_vline(xintercept = r$crit, colour = p$referencia, linetype = "dashed", linewidth = 0.95) +
            ggplot2::geom_vline(xintercept = r$chi2, colour = p$destaque, linewidth = 1.15) +
            ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
            ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
            ggplot2::labs(
              title = sprintf_p(
                tr("χ² = %s | crítico = %s | valor-p = %s", "χ² = %s | critical = %s | p-value = %s"),
                fmt_num(r$chi2, 2), fmt_num(r$crit, 2), fmt_p_app(r$valor_p)
              ),
              x = sprintf_p("χ² (%s = %d)", tr("gl", "df"), r$gl),
              y = tr("Densidade", "Density"),
              caption = com_cores(
                tr(
                  "Linha e área {destaque_f}: χ² observado e valor-p | Tracejada {referencia_f}: corte crítico (α = %s)",
                  "{Destaque} line and area: observed χ² and p-value | {Referencia} dashed: critical cutoff (α = %s)"
                ),
                modo()
              ) |> sprintf_p(fmt_pct(input$alpha_ad, 0))
            ) +
            tema_grafico(modo())
        )
      }

      rot_obs <- tr("Observado (Oi)", "Observed (Oi)")
      rot_esp <- tr("Esperado (Ei)", "Expected (Ei)")
      cats_f <- factor(r$categorias, levels = r$categorias)
      df <- data.frame(
        cat = rep(cats_f, 2L),
        tipo = factor(c(rep(rot_obs, r$k), rep(rot_esp, r$k)), levels = c(rot_obs, rot_esp)),
        freq = c(r$o, r$e),
        stringsAsFactors = FALSE
      )

      ggplot2::ggplot(df, ggplot2::aes(x = cat, y = freq, fill = tipo)) +
        ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.68), width = 0.62) +
        ggplot2::scale_fill_manual(values = c(p$destaque, p$referencia)) +
        ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
        ggplot2::labs(
          title = sprintf_p(
            "χ² = %s | %s = %d | %s = %s",
            fmt_num(r$chi2, 2), tr("gl", "df"), r$gl, tr("valor-p", "p-value"), fmt_p_app(r$valor_p)
          ),
          x = pr$eixo_x,
          y = tr("Frequência", "Frequency"),
          fill = NULL,
          caption = com_cores(
            tr(
              "Barras {destaque_f_pl}: observado (Oi) | Barras {referencia_f_pl}: esperado sob H0 (Ei)",
              "{Destaque} bars: observed (Oi) | {Referencia} bars: expected under H0 (Ei)"
            ),
            modo()
          )
        ) +
        tema_grafico(modo()) +
        ggplot2::theme(legend.position = "top")
    }, alt = shiny::reactive({
      r <- res()
      sprintf_p(
        tr(
          "Gráfico do teste qui-quadrado de aderência com %d categorias: qui-quadrado igual a %s, %d graus de liberdade e valor-p igual a %s.",
          "Chi-squared goodness-of-fit chart with %d categories: chi-squared equals %s, %d degrees of freedom and p-value equals %s."
        ),
        r$k, fmt_num(r$chi2, 2), r$gl, fmt_p_app(r$valor_p)
      )
    }))

    output$tabela_ad <- shiny::renderUI({
      r <- res()
      df <- data.frame(
        Cat = r$categorias,
        Obs = fmt_num(r$o, 0),
        Esp = fmt_num(r$e, 2),
        Dif = fmt_num(r$dif, 2),
        Contrib = fmt_num(r$contrib, 2),
        stringsAsFactors = FALSE
      )
      names(df) <- c(tr("Categoria", "Category"), "Oᵢ", "Eᵢ", "Oᵢ − Eᵢ", "(Oᵢ − Eᵢ)²/Eᵢ")
      tabela_html(df, c("", "num", "num", "num", "num"))
    })

    output$leitura_ad <- shiny::renderUI({
      r <- res()
      idx_maior <- which.max(r$contrib)
      aviso_e <- if (r$n_menor_5 > 0) {
        shiny::p(
          class = "small text-danger fw-semibold mb-1",
          sprintf_p(
            tr(
              "Atenção: %d de %d categorias têm Eᵢ < 5 (menor Eᵢ = %s). Agrupe classes adjacentes antes de confiar na cauda da χ².",
              "Warning: %d of %d categories have Eᵢ < 5 (smallest Eᵢ = %s). Pool adjacent cells before relying on the χ² tail."
            ),
            r$n_menor_5, r$k, fmt_num(r$min_e, 2)
          )
        )
      } else {
        NULL
      }

      aviso_gl <- if (r$gl_bruto < 1L) {
        shiny::p(
          class = "small text-danger mb-1",
          tr(
            "O desconto m excedeu k − 2; gl foi mantido no piso mínimo 1.",
            "Discount m exceeded k − 2; df was floored at 1."
          )
        )
      } else {
        NULL
      }

      resumo <- shiny::p(
        class = "small mb-0",
        sprintf_p(
          tr(
            "Maior parcela de χ² na categoria %s: Oᵢ = %s contra Eᵢ = %s, contribuindo com %s (%s do total). Razão de verossimilhanças G² = %s (valor-p = %s).",
            "Largest contribution to χ² in category %s: Oᵢ = %s vs. Eᵢ = %s, adding %s (%s of total). Likelihood-ratio G² = %s (p-value = %s)."
          ),
          r$categorias[idx_maior],
          fmt_num(r$o[idx_maior], 0),
          fmt_num(r$e[idx_maior], 2),
          fmt_num(r$contrib[idx_maior], 2),
          if (r$chi2 > 0) fmt_pct(r$contrib[idx_maior] / r$chi2, 1) else fmt_pct(0, 1),
          fmt_num(r$g2, 2),
          fmt_p_app(r$valor_p_g2)
        )
      )

      shiny::tagList(aviso_e, aviso_gl, resumo)
    })
  })
}
