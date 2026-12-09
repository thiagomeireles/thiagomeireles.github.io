# =============================================================================
# Script:  mod_alem_qui2.R (Para ir além: amostras pequenas e Fisher exato)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-08
#
# Entrada:
#   - Contagens (a, b; c, d) de tabela 2 × 2, preset dos livros, alternativa H₁
#     e nível α (com botão Multiplicar × 3 mantendo proporções e θ̂ fixos)
# Saída:
#   - Value boxes, distribuição hipergeométrica condicional P(N₁₁ = k | margens)
#     destacando a cauda exata de Fisher, tabela comparativa e Entenda/Cuidados
# =============================================================================

mod_alem_qui2_ui <- function(id) {
  ns <- shiny::NS(id)
  pr_lista <- presets_2x2()
  escolhas_pr <- stats::setNames(names(pr_lista), purrr::map_chr(pr_lista, "rotulo"))

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 340,
      shiny::selectInput(
        ns("preset_2x2"),
        tr("Tabela 2 × 2 de partida", "Starting 2 × 2 table"),
        choices = escolhas_pr,
        selected = "fronteira_17"
      ),
      shiny::uiOutput(ns("nota_preset_2x2")),
      bslib::layout_columns(
        col_widths = c(6, 6),
        shiny::numericInput(ns("c_a"), tr("Linha 1, Sim (a)", "Row 1, Yes (a)"), value = 2, min = 0, max = 50000, step = 1),
        shiny::numericInput(ns("c_b"), tr("Linha 1, Não (b)", "Row 1, No (b)"), value = 7, min = 0, max = 50000, step = 1)
      ),
      bslib::layout_columns(
        col_widths = c(6, 6),
        shiny::numericInput(ns("c_c"), tr("Linha 2, Sim (c)", "Row 2, Yes (c)"), value = 6, min = 0, max = 50000, step = 1),
        shiny::numericInput(ns("c_d"), tr("Linha 2, Não (d)", "Row 2, No (d)"), value = 2, min = 0, max = 50000, step = 1)
      ),
      shiny::div(
        class = "d-flex flex-wrap gap-2 mb-3",
        shiny::actionButton(ns("mult3"), tr("Multiplicar células × 3", "Multiply cells × 3"), class = "btn-sm btn-outline-primary"),
        shiny::actionButton(ns("restaurar_2x2"), tr("Restaurar exemplo", "Reset example"), class = "btn-sm btn-outline-secondary")
      ),
      shiny::radioButtons(
        ns("alt_2x2"),
        tr("Alternativa H₁ (para p₁ − p₂)", "Alternative H₁ (for p₁ − p₂)"),
        choices = stats::setNames(
          c("bilateral", "maior", "menor"),
          c("≠ 0", "> 0", "< 0")
        ),
        selected = "bilateral",
        inline = TRUE
      ),
      shiny::sliderInput(
        ns("alpha_2x2"),
        tr("Nível de significância α", "Significance level α"),
        min = 0.01, max = 0.10, value = 0.05, step = 0.01
      )
    ),
    bslib::layout_columns(
      fill = FALSE,
      bslib::value_box(
        title = tr("Teste exato de Fisher (valor-p)", "Fisher's exact test (p-value)"),
        value = shiny::textOutput(ns("vb_fisher_2x2")),
        shiny::textOutput(ns("vb_fisher_2x2_sub")),
        theme = "primary"
      ),
      bslib::value_box(
        title = tr("Razão de chances θ̂ e p̂₁ − p̂₂", "Odds ratio θ̂ and p̂₁ − p̂₂"),
        value = shiny::textOutput(ns("vb_or_2x2")),
        shiny::textOutput(ns("vb_or_2x2_sub")),
        theme = "info"
      ),
      bslib::value_box(
        title = tr("Menor frequência esperada Eᵢⱼ", "Smallest expected count Eᵢⱼ"),
        value = shiny::textOutput(ns("vb_esp_2x2")),
        shiny::textOutput(ns("vb_esp_2x2_sub")),
        theme = NULL
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(shiny::textOutput(ns("titulo_graf_2x2"))),
        bslib::card_body(shiny::plotOutput(ns("grafico_hiper"), height = "360px"))
      ),
      bslib::card(
        bslib::card_header(tr("Comparação entre métodos em tabela 2 × 2", "Method comparison in a 2 × 2 table")),
        bslib::card_body(
          shiny::uiOutput(ns("tabela_fisher")),
          shiny::hr(),
          shiny::uiOutput(ns("alerta_fisher"))
        )
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(texto_alem_qui2())
      ),
      cartao_cuidados(tr("Cuidados", "Watch out"), cuidados_alem_qui2())
    )
  )
}

mod_alem_qui2_server <- function(id, modo = shiny::reactive("light")) {
  shiny::moduleServer(id, function(input, output, session) {
    aplicar_preset_2x2 <- function(chave) {
      pr <- presets_2x2()[[chave]]
      if (is.null(pr)) return(invisible(NULL))
      shiny::updateNumericInput(session, "c_a", value = pr$a)
      shiny::updateNumericInput(session, "c_b", value = pr$b)
      shiny::updateNumericInput(session, "c_c", value = pr$c_val)
      shiny::updateNumericInput(session, "c_d", value = pr$d)
      shiny::updateRadioButtons(session, "alt_2x2", selected = pr$alt)
      shiny::updateSliderInput(session, "alpha_2x2", value = pr$alpha)
    }

    shiny::observeEvent(input$preset_2x2, {
      aplicar_preset_2x2(input$preset_2x2)
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$restaurar_2x2, {
      aplicar_preset_2x2(input$preset_2x2)
    })

    shiny::observeEvent(input$mult3, {
      shiny::req(is.finite(input$c_a), is.finite(input$c_b), is.finite(input$c_c), is.finite(input$c_d))
      if ((input$c_a + input$c_b + input$c_c + input$c_d) * 3 > 30000) {
        shiny::showNotification(
          tr("Com n acima de 30.000 a multiplicação fica desativada.", "Multiplying is disabled once n would exceed 30,000."),
          type = "warning"
        )
        return()
      }
      shiny::updateNumericInput(session, "c_a", value = as.integer(round(input$c_a * 3)))
      shiny::updateNumericInput(session, "c_b", value = as.integer(round(input$c_b * 3)))
      shiny::updateNumericInput(session, "c_c", value = as.integer(round(input$c_c * 3)))
      shiny::updateNumericInput(session, "c_d", value = as.integer(round(input$c_d * 3)))
    })

    res <- shiny::reactive({
      vals <- c(input$c_a, input$c_b, input$c_c, input$c_d)
      shiny::validate(
        shiny::need(
          all(is.finite(vals)) && all(vals >= 0) && all(vals == floor(vals)),
          tr("Informe contagens inteiras não negativas nas quatro células.", "Enter non-negative integer counts in all four cells.")
        ),
        shiny::need(
          (vals[1] + vals[2]) > 0 && (vals[3] + vals[4]) > 0 && (vals[1] + vals[3]) > 0 && (vals[2] + vals[4]) > 0,
          tr("Cada linha e cada coluna precisam ter soma maior que zero.", "Every row and every column must have a positive marginal total.")
        )
      )
      shiny::req(input$alt_2x2, is.finite(input$alpha_2x2))
      comparar_fisher_qui2(vals[1], vals[2], vals[3], vals[4], alt = input$alt_2x2, alpha = input$alpha_2x2)
    })

    output$nota_preset_2x2 <- shiny::renderUI({
      pr <- presets_2x2()[[input$preset_2x2]]
      shiny::req(!is.null(pr))
      alterado <- !identical(as.integer(input$c_a), pr$a) ||
        !identical(as.integer(input$c_b), pr$b) ||
        !identical(as.integer(input$c_c), pr$c_val) ||
        !identical(as.integer(input$c_d), pr$d)
      if (isTRUE(alterado)) {
        return(shiny::p(
          class = "small text-muted mb-2",
          tr(
            "Contagens editadas em relação ao exemplo selecionado (use 'Restaurar exemplo' para voltar).",
            "Cell counts edited from the selected preset (click 'Reset example' to restore)."
          )
        ))
      }
      shiny::p(class = "small text-muted mb-2", pr$nota)
    })

    output$vb_fisher_2x2 <- shiny::renderText({
      fmt_p_app(res()$p_fisher)
    })

    output$vb_fisher_2x2_sub <- shiny::renderText({
      r <- res()
      sprintf_p(
        tr("χ² s/ corr.: %s | Yates: %s", "Uncorr. χ²: %s | Yates: %s"),
        fmt_p_app(r$p_qui2), fmt_p_app(r$p_yates)
      )
    })

    output$vb_or_2x2 <- shiny::renderText({
      r <- res()
      suf <- if (r$or_haldane) tr(" (+0,5)", " (+0.5)") else ""
      paste0("θ̂ = ", fmt_num(r$or_est, 2), suf)
    })

    output$vb_or_2x2_sub <- shiny::renderText({
      r <- res()
      sprintf_p(
        tr("IC %s: %s | p̂₁ − p̂₂ = %s", "%s CI: %s | p̂₁ − p̂₂ = %s"),
        fmt_pct(1 - input$alpha_2x2, 0),
        fmt_ic(r$ic_or[1], r$ic_or[2], 2),
        fmt_num(r$dif_p, 3)
      )
    })

    output$vb_esp_2x2 <- shiny::renderText({
      r <- res()
      sprintf_p("%s (n = %s)", fmt_num(r$min_esp, 2), fmt_num(r$n, 0))
    })

    output$vb_esp_2x2_sub <- shiny::renderText({
      if (res()$min_esp < 5) {
        tr("Eᵢⱼ < 5: prefira o teste exato de Fisher", "Eᵢⱼ < 5: prefer Fisher's exact test")
      } else {
        tr("Eᵢⱼ ≥ 5: aproximação χ² adequada", "Eᵢⱼ ≥ 5: χ² approximation is adequate")
      }
    })

    output$titulo_graf_2x2 <- shiny::renderText({
      tr(
        "Distribuição hipergeométrica condicional P(N₁₁ = k | margens fixas)",
        "Conditional hypergeometric distribution P(N₁₁ = k | fixed margins)"
      )
    })

    output$grafico_hiper <- shiny::renderPlot({
      r <- res()
      p <- paleta_modo(modo())
      df_h <- r$hiper_df

      if (nrow(df_h) > 45L) {
        media_h <- r$n1 * r$s1 / r$n
        dp_h <- sqrt(r$n1 * r$s1 * r$n2 * r$s2 / ((r$n^2) * max(1, r$n - 1)))
        k_obs <- df_h$k[df_h$observado]
        lim_inf <- min(k_obs - 2, floor(media_h - 4.5 * dp_h))
        lim_sup <- max(k_obs + 2, ceiling(media_h + 4.5 * dp_h))
        df_h <- df_h[df_h$k >= lim_inf & df_h$k <= lim_sup, , drop = FALSE]
      }

      rot_cauda <- tr("Soma no valor-p de Fisher", "Included in Fisher's p-value")
      rot_fora <- tr("Fora da região extrema", "Outside extreme tail")
      df_h$grupo <- factor(ifelse(df_h$na_cauda, rot_cauda, rot_fora), levels = c(rot_cauda, rot_fora))
      df_obs <- df_h[df_h$observado, , drop = FALSE]

      ggplot2::ggplot(df_h, ggplot2::aes(x = k, y = prob, fill = grupo)) +
        ggplot2::geom_col(width = 0.72) +
        ggplot2::geom_point(
          data = df_obs,
          ggplot2::aes(x = k, y = prob),
          inherit.aes = FALSE,
          colour = p$referencia,
          size = 3.6
        ) +
        ggplot2::scale_fill_manual(values = c(p$destaque, p$neutro)) +
        ggplot2::scale_x_continuous(breaks = pretty(df_h$k, n = min(12L, nrow(df_h)))) +
        ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
        ggplot2::labs(
          title = sprintf_p(
            tr("a observado = %s | P(N11 = a) = %s | Fisher p = %s", "observed a = %s | P(N11 = a) = %s | Fisher p = %s"),
            fmt_num(r$mat[1, 1], 0),
            fmt_p_app(df_obs$prob[1]),
            fmt_p_app(r$p_fisher)
          ),
          x = tr("Contagem possível k na célula (1, 1)", "Possible count k in cell (1, 1)"),
          y = tr("Probabilidade sob H0", "Null probability"),
          fill = NULL,
          caption = com_cores(
            tr(
              "Barras {destaque_f_pl}: somadas no valor-p exato | Ponto {referencia}: célula observada a",
              "{Destaque} bars: summed into exact p-value | {Referencia} dot: observed cell a"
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
          "Gráfico de barras da distribuição hipergeométrica condicional sob H0 para n igual a %s: célula observada a igual a %s e valor-p exato de Fisher igual a %s.",
          "Bar chart of the null conditional hypergeometric distribution for n equal to %s: observed cell a equals %s and Fisher's exact p-value equals %s."
        ),
        fmt_num(r$n, 0), fmt_num(r$mat[1, 1], 0), fmt_p_app(r$p_fisher)
      )
    }))

    output$tabela_fisher <- shiny::renderUI({
      r <- res()
      rot_dec <- \(rej) if (rej) tr("Rejeita H₀", "Reject H₀") else tr("Não rejeita", "Do not reject")
      rot_est_sem <- if (identical(input$alt_2x2, "bilateral")) {
        sprintf_p("χ² = %s (z² = %s)", fmt_num(r$chi2, 2), fmt_num(r$z_stat^2, 2))
      } else {
        sprintf_p("Z = %s", fmt_num(r$z_stat, 2))
      }

      df <- data.frame(
        Metodo = c(
          tr("χ² / Z sem correção (M&B e A&F)", "Uncorrected χ² / Z (M&B & A&F)"),
          tr("Razão de verossimilhanças G²", "Likelihood-ratio G²"),
          tr("χ² com correção de Yates (padrão R)", "Yates-corrected χ² (R default)"),
          tr("Teste exato de Fisher (hipergeométrica)", "Fisher's exact test (hypergeometric)")
        ),
        Estat = c(
          rot_est_sem,
          sprintf_p("G² = %s", fmt_num(r$g2, 2)),
          sprintf_p("χ²_Y = %s", fmt_num(r$chi2_yates, 2)),
          sprintf_p("a = %s", fmt_num(r$mat[1, 1], 0))
        ),
        ValorP = c(
          fmt_p_app(r$p_qui2),
          fmt_p_app(r$p_g2),
          fmt_p_app(r$p_yates),
          fmt_p_app(r$p_fisher)
        ),
        Decisao = c(
          rot_dec(r$rej_qui2),
          rot_dec(r$rej_g2),
          rot_dec(r$rej_yates),
          rot_dec(r$rej_fisher)
        ),
        stringsAsFactors = FALSE
      )
      names(df) <- c(
        tr("Método", "Method"),
        tr("Estatística", "Statistic"),
        tr("Valor-p", "p-value"),
        sprintf_p(tr("Decisão (%s)", "Decision (%s)"), fmt_pct(input$alpha_2x2, 0))
      )
      tabela_html(df, c("", "num", "num", ""))
    })

    output$alerta_fisher <- shiny::renderUI({
      r <- res()
      diverge <- length(unique(c(r$rej_qui2, r$rej_yates, r$rej_fisher))) > 1L
      msg_esp <- if (r$min_esp < 5) {
        shiny::p(
          class = "small text-danger fw-semibold mb-1",
          sprintf_p(
            tr(
              "Menor frequência esperada = %s (< 5): a aproximação contínua χ² não é segura; baseie a decisão no teste exato de Fisher.",
              "Smallest expected count = %s (< 5): the continuous χ² approximation is unreliable; base the decision on Fisher's exact test."
            ),
            fmt_num(r$min_esp, 2)
          )
        )
      } else {
        shiny::p(
          class = "small fw-semibold mb-1",
          sprintf_p(
            tr(
              "Menor frequência esperada = %s (≥ 5): a aproximação χ² já acompanha de perto o teste exato.",
              "Smallest expected count = %s (≥ 5): the χ² approximation tracks the exact test closely."
            ),
            fmt_num(r$min_esp, 2)
          )
        )
      }

      msg_caudas <- shiny::p(
        class = "small mb-0",
        sprintf_p(
          tr(
            "Proporções nas linhas: p̂₁ = %s vs. p̂₂ = %s. Valores-p exatos de Fisher nas três direções: unilateral > 0 = %s, unilateral < 0 = %s e bilateral = %s%s.",
            "Row proportions: p̂₁ = %s vs. p̂₂ = %s. Exact Fisher p-values across alternatives: right-tailed (> 0) = %s, left-tailed (< 0) = %s and two-sided = %s%s."
          ),
          fmt_pct(r$p1, 1),
          fmt_pct(r$p2, 1),
          fmt_p_app(r$p_fisher_maior),
          fmt_p_app(r$p_fisher_menor),
          fmt_p_app(r$p_fisher_bilat),
          if (diverge) {
            tr(" — note que a decisão ao nível α muda conforme o método escolhido", " — notice that the α-level decision changes across methods")
          } else {
            ""
          }
        )
      )

      shiny::tagList(msg_esp, msg_caudas)
    })
  })
}
