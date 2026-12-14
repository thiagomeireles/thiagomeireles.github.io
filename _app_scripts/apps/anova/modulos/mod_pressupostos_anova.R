# =============================================================================
# Script:  mod_pressupostos_anova.R (Aba 2: Pressupostos, Bartlett e robustez)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-14
#
# Entrada:
#   - Base ativa da Aba 1 ou cenário de diagnóstico (homocedástico, variâncias
#     desiguais balanceadas/desbalanceadas, t(3) de caudas pesadas ou log-normal),
#     transformação log(Y) opcional e nível α
# Saída:
#   - Value boxes, resíduos por grupo com faixas ±Sₑ e ±2Sₑ (Fig. 15.3), Q-Q
#     empírico (type = 5), tabela comparando F clássico, F de Welch, Kruskal-Wallis
#     e Bartlett (M, C e K²) e cartões Entenda e Cuidados
# =============================================================================

mod_pressupostos_anova_ui <- function(id) {
  ns <- shiny::NS(id)
  cen_lista <- cenarios_pressupostos()
  escolhas_cen <- stats::setNames(names(cen_lista), purrr::map_chr(cen_lista, "rotulo"))

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 340,
      shiny::selectInput(
        ns("fonte_pr"),
        tr("Fonte dos dados para diagnóstico", "Data source for diagnostics"),
        choices = escolhas_cen,
        selected = "aba1"
      ),
      shiny::uiOutput(ns("nota_fonte_pr")),
      shiny::conditionalPanel(
        condition = "input.fonte_pr != 'aba1'",
        ns = ns,
        shiny::actionButton(
          ns("sortear_pr"),
          tr("Sortear nova amostra de diagnóstico", "Draw new diagnostic sample"),
          class = "btn-sm btn-primary mb-2"
        )
      ),
      shiny::checkboxInput(
        ns("usar_log"),
        tr("Aplicar transformação log(Y) (exige Y > 0)", "Apply log(Y) transformation (requires Y > 0)"),
        value = FALSE
      ),
      shiny::uiOutput(ns("aviso_log")),
      shiny::sliderInput(
        ns("alpha_pr"),
        tr("Nível de significância α", "Significance level α"),
        min = 0.01, max = 0.10, value = 0.05, step = 0.01
      )
    ),
    bslib::layout_columns(
      fill = FALSE,
      bslib::value_box(
        title = tr("Teste de Bartlett (K² = M / C)", "Bartlett's test (K² = M / C)"),
        value = shiny::textOutput(ns("vb_bart")),
        shiny::textOutput(ns("vb_bart_sub")),
        theme = "primary"
      ),
      bslib::value_box(
        title = tr("Razão de dispersão (máx Sᵢ / mín Sᵢ)", "Spread ratio (max Sᵢ / min Sᵢ)"),
        value = shiny::textOutput(ns("vb_razao_dp")),
        shiny::textOutput(ns("vb_razao_dp_sub")),
        theme = "info"
      ),
      bslib::value_box(
        title = tr("F clássico vs. Welch vs. Kruskal-Wallis", "Classical F vs. Welch vs. Kruskal-Wallis"),
        value = shiny::textOutput(ns("vb_rob")),
        shiny::textOutput(ns("vb_rob_sub")),
        theme = NULL
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(6, 6)),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(tr("Resíduos por grupo e faixas ±Sₑ, ±2Sₑ (Fig. 15.3)", "Residuals by group and ±Sₑ, ±2Sₑ bands (Fig. 15.3)")),
        bslib::card_body(shiny::plotOutput(ns("grafico_res"), height = "350px"))
      ),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(tr("Normalidade dos resíduos (Q-Q) e métodos alternativos", "Residual normality (Q-Q) and alternative tests")),
        bslib::card_body(
          shiny::plotOutput(ns("grafico_qq"), height = "225px"),
          shiny::hr(),
          shiny::uiOutput(ns("tabela_testes_pr"))
        )
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(texto_pressupostos_anova())
      ),
      cartao_cuidados(tr("Cuidados", "Watch out"), cuidados_pressupostos_anova())
    )
  )
}

mod_pressupostos_anova_server <- function(id, modo, anova_reativa) {
  shiny::moduleServer(id, function(input, output, session) {
    alpha_d <- shiny::reactive(input$alpha_pr) |> shiny::debounce(200)

    df_cenario <- shiny::reactive({
      input$sortear_pr
      cen_id <- input$fonte_pr
      shiny::req(!is.null(cen_id), !identical(cen_id, "aba1"))
      gerar_amostra_pressupostos(cen_id)
    })

    dados_brutos <- shiny::reactive({
      cen_id <- input$fonte_pr
      shiny::req(cen_id)
      if (identical(cen_id, "aba1")) {
        an1 <- anova_reativa()
        shiny::req(!is.null(an1))
        list(
          df = an1$df,
          rotulo_curto = an1$rotulo_curto,
          eixo_x = an1$eixo_x,
          eixo_y = an1$eixo_y
        )
      } else {
        cen <- cenarios_pressupostos()[[cen_id]]
        shiny::req(!is.null(cen))
        list(
          df = df_cenario(),
          rotulo_curto = cen$rotulo,
          eixo_x = tr("Grupo", "Group"),
          eixo_y = "Y"
        )
      }
    })

    log_aplicado <- shiny::reactive({
      db <- dados_brutos()
      isTRUE(input$usar_log) && all(db$df$y > 0)
    })

    output$aviso_log <- shiny::renderUI({
      db <- dados_brutos()
      if (isTRUE(input$usar_log) && any(db$df$y <= 0)) {
        shiny::p(
          class = "small text-danger mb-2",
          tr(
            "Transformação log(Y) ignorada: a amostra contém valores zero ou negativos.",
            "log(Y) transformation skipped: the sample contains zero or negative values."
          )
        )
      } else {
        NULL
      }
    })

    an_diag <- shiny::reactive({
      db <- dados_brutos()
      shiny::req(is.finite(alpha_d()))
      df_uso <- db$df
      eixo_y_uso <- db$eixo_y
      if (log_aplicado()) {
        df_uso$y <- log(df_uso$y)
        eixo_y_uso <- paste0("log(", db$eixo_y, ")")
      }
      calcular_anova_um_fator(
        df = df_uso,
        alpha = alpha_d(),
        rotulo_curto = db$rotulo_curto,
        eixo_x = db$eixo_x,
        eixo_y = eixo_y_uso,
        digitos = 2L
      )
    })

    output$nota_fonte_pr <- shiny::renderUI({
      cen_id <- input$fonte_pr
      shiny::req(cen_id)
      if (identical(cen_id, "aba1")) {
        an1 <- anova_reativa()
        shiny::req(!is.null(an1))
        nota_dados_ativos(an1)
      } else {
        cen <- cenarios_pressupostos()[[cen_id]]
        shiny::p(class = "small text-muted mb-2", cen$nota)
      }
    })

    output$vb_bart <- shiny::renderText({
      an <- an_diag()
      if (!is.finite(an$bart_k2)) return("—")
      fmt_num(an$bart_k2, 3)
    })

    output$vb_bart_sub <- shiny::renderText({
      an <- an_diag()
      if (!is.finite(an$bart_k2)) return(tr("Variância nula em algum grupo", "Zero variance in at least one group"))
      dec_b <- if (an$bart_p < an$alpha) {
        tr("rejeita homocedasticidade", "rejects equal variances")
      } else {
        tr("não rejeita σᵢ² iguais", "does not reject equal σᵢ²")
      }
      sprintf_p(
        tr("valor-p = %s (%s)", "p-value = %s (%s)"),
        fmt_p_app(an$bart_p), dec_b
      )
    })

    output$vb_razao_dp <- shiny::renderText({
      an <- an_diag()
      if (!is.finite(an$razao_dp)) return("—")
      paste0(fmt_num(an$razao_dp, 2), "×")
    })

    output$vb_razao_dp_sub <- shiny::renderText({
      an <- an_diag()
      regra <- if (is.finite(an$razao_dp) && an$razao_dp > 2) {
        tr("> 2: prefira Welch / DPs separados", "> 2: prefer Welch / separate SDs")
      } else {
        tr("≤ 2: Sₑ combinado aceitável (A&F p. 401)", "≤ 2: pooled Sₑ acceptable (A&F p. 401)")
      }
      sprintf(
        tr("mín Sᵢ = %s | máx Sᵢ = %s (%s)", "min Sᵢ = %s | max Sᵢ = %s (%s)"),
        fmt_num(min(an$sds_g), 2), fmt_num(max(an$sds_g), 2), regra
      )
    })

    output$vb_rob <- shiny::renderText({
      an <- an_diag()
      sprintf_p("p(F) = %s", fmt_p_app(an$p_val))
    })

    output$vb_rob_sub <- shiny::renderText({
      an <- an_diag()
      sprintf_p(
        "Welch: %s | K-W: %s",
        fmt_p_app(an$welch_p), fmt_p_app(an$kw_p)
      )
    })

    output$grafico_res <- shiny::renderPlot({
      an <- an_diag()
      p <- paleta_modo(modo())
      df_r <- data.frame(
        grupo = an$df$grupo,
        x_num = as.numeric(an$df$grupo) + jitter_deterministico(an$df$grupo, amplitude = 0.13),
        res = an$residuos,
        stringsAsFactors = FALSE
      )

      ggplot2::ggplot(df_r, ggplot2::aes(x = x_num, y = res)) +
        ggplot2::geom_hline(yintercept = 0, colour = p$referencia, linetype = "dashed", linewidth = 0.9) +
        ggplot2::geom_hline(yintercept = c(-an$se, an$se), colour = p$apoio, linetype = "dotted", linewidth = 0.75) +
        ggplot2::geom_hline(yintercept = c(-2 * an$se, 2 * an$se), colour = p$secundario, linetype = "dotted", linewidth = 0.65) +
        ggplot2::geom_point(
          colour = p$destaque,
          alpha = 0.78,
          size = 2.2
        ) +
        ggplot2::scale_x_continuous(
          breaks = seq_len(an$k),
          labels = an$niveis
        ) +
        ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
        ggplot2::labs(
          title = sprintf(
            tr("DP residual = %s | razão máx / mín DP = %s×", "Residual SD = %s | max / min SD ratio = %s×"),
            fmt_num(an$se, 2), fmt_num(an$razao_dp, 2)
          ),
          x = an$eixo_x,
          y = if (log_aplicado()) tr("Resíduo em log(Y)", "Residual on log(Y)") else expression(e[ij] == y[ij] - bar(y)[i]),
          caption = com_cores(
            tr(
              "Tracejado {referencia}: zero. Pontilhados: ±1 e ±2 DPs residuais (Morettin e Bussab, Fig. 15.3).",
              "{Referencia} dashed line: zero. Dotted lines: ±1 and ±2 residual SDs (Morettin & Bussab, Fig. 15.3)."
            ),
            modo()
          )
        ) +
        tema_grafico(modo())
    }, alt = shiny::reactive({
      an <- an_diag()
      sprintf(
        tr(
          "Resíduos por grupo com Sₑ = %s e razão entre maior e menor desvio padrão igual a %s.",
          "Residuals by group with Sₑ = %s and max-to-min standard deviation ratio equal to %s."
        ),
        fmt_num(an$se, 2), fmt_num(an$razao_dp, 2)
      )
    }))

    output$grafico_qq <- shiny::renderPlot({
      an <- an_diag()
      p <- paleta_modo(modo())
      qq <- dados_qq_residuos(an$residuos)

      ggplot2::ggplot(qq$df, ggplot2::aes(x = z, y = res)) +
        ggplot2::geom_abline(
          intercept = qq$intercepto,
          slope = qq$inclinacao,
          colour = p$referencia,
          linewidth = 0.95
        ) +
        ggplot2::geom_point(colour = p$destaque, alpha = 0.8, size = 2.1) +
        ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
        ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
        ggplot2::labs(
          title = tr("Gráfico Q-Q normal dos resíduos", "Normal Q-Q plot of residuals"),
          x = tr("Quantis da N(0, 1)", "N(0, 1) theoretical quantiles"),
          y = tr("Resíduos ordenados", "Ordered residuals"),
          caption = tr("Posições empíricas (i − 0,5)/N (quantile type = 5)", "Empirical positions (i − 0.5)/N (quantile type = 5)")
        ) +
        tema_grafico(modo())
    }, alt = shiny::reactive({
      an <- an_diag()
      sprintf(
        tr("Gráfico Q-Q normal dos %d resíduos da ANOVA.", "Normal Q-Q plot of the %d ANOVA residuals."),
        an$n_tot
      )
    }))

    output$tabela_testes_pr <- shiny::renderUI({
      an <- an_diag()
      rot_dec <- function(p_v, h0_medias = TRUE) {
        if (!is.finite(p_v)) return("—")
        if (p_v < an$alpha) {
          if (h0_medias) tr("Rejeitar μᵢ iguais", "Reject equal μᵢ") else tr("Rejeitar σᵢ² iguais", "Reject equal σᵢ²")
        } else {
          if (h0_medias) tr("Não rejeitar μᵢ iguais", "Do not reject equal μᵢ") else tr("Não rejeitar σᵢ² iguais", "Do not reject equal σᵢ²")
        }
      }

      df_t <- data.frame(
        Teste = c(
          tr("ANOVA F clássica (Sₑ combinado)", "Classical ANOVA F (pooled Sₑ)"),
          tr("ANOVA F de Welch (σᵢ livres)", "Welch one-way F (unequal σᵢ)"),
          tr("Kruskal-Wallis H (postos)", "Kruskal-Wallis H (ranks)"),
          tr("Bartlett K² = M / C (homoced.)", "Bartlett K² = M / C (equal var.)")
        ),
        Estat = c(
          sprintf("F = %s", fmt_num(an$f_val, 2)),
          if (is.finite(an$welch_f)) sprintf("F = %s", fmt_num(an$welch_f, 2)) else "—",
          sprintf("H = %s", fmt_num(an$kw_h, 2)),
          if (is.finite(an$bart_k2)) sprintf("K² = %s", fmt_num(an$bart_k2, 3)) else "—"
        ),
        GL = c(
          sprintf("(%d, %d)", an$gl_ent, an$gl_den),
          if (is.finite(an$welch_gl2)) sprintf("(%d, %s)", as.integer(an$welch_gl1), fmt_num(an$welch_gl2, 1)) else "—",
          as.character(an$gl_ent),
          as.character(an$gl_ent)
        ),
        Pval = c(
          fmt_p_app(an$p_val),
          fmt_p_app(an$welch_p),
          fmt_p_app(an$kw_p),
          fmt_p_app(an$bart_p)
        ),
        Leitura = c(
          rot_dec(an$p_val, TRUE),
          rot_dec(an$welch_p, TRUE),
          rot_dec(an$kw_p, TRUE),
          rot_dec(an$bart_p, FALSE)
        ),
        stringsAsFactors = FALSE
      )
      names(df_t) <- c(
        tr("Procedimento", "Procedure"),
        tr("Estatística", "Statistic"),
        tr("gl", "df"),
        tr("valor-p", "p-value"),
        tr("Leitura", "Reading")
      )

      nota_bart <- if (is.finite(an$bart_m)) {
        shiny::p(
          class = "small text-muted mt-2 mb-0",
          sprintf(
            tr(
              "Decomposição de Bartlett (seção 15.5, p. 442): M = %s, fator C = %s, K² = M/C = %s.",
              "Bartlett breakdown (section 15.5, p. 442): M = %s, factor C = %s, K² = M/C = %s."
            ),
            fmt_num(an$bart_m, 3), fmt_num(an$bart_c, 3), fmt_num(an$bart_k2, 3)
          )
        )
      } else {
        NULL
      }

      shiny::tagList(
        tabela_html(df_t, c("", "num", "num", "num", "leitura")),
        nota_bart
      )
    })
  })
}
