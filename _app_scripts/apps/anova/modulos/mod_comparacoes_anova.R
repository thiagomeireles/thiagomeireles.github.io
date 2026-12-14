# =============================================================================
# Script:  mod_comparacoes_anova.R (Aba 3: Comparações múltiplas e contrastes)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-14
#
# Entrada:
#   - Objeto reativo anova_reativa() da Aba 1, nível global α, método de IC
#     para o gráfico e tipo de contraste linear Σ aᵢμᵢ
# Saída:
#   - Value boxes (pares e FWER sem ajuste, multiplicadores críticos e pares
#     significativos), gráfico de intervalos simultâneos, tabela par a par,
#     avaliação de contraste linear (t isolado vs. Scheffé) e cartões Entenda
#     e Cuidados
# =============================================================================

mod_comparacoes_anova_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 340,
      shiny::uiOutput(ns("nota_dados_comp")),
      shiny::sliderInput(
        ns("alpha_comp"),
        tr("Nível de erro global α (FWER)", "Family-wise error rate α (FWER)"),
        min = 0.01, max = 0.10, value = 0.05, step = 0.01
      ),
      shiny::radioButtons(
        ns("metodo_ic"),
        tr("Intervalos exibidos no gráfico", "Intervals shown in plot"),
        choices = stats::setNames(
          c("todos", "tukey", "bonferroni", "scheffe"),
          c(
            tr("Comparar os 4 métodos lado a lado", "Compare all 4 methods side by side"),
            tr("Tukey HSD (amplitude studentizada Q)", "Tukey HSD (Studentized range Q)"),
            tr("Bonferroni (α / c, c = I(I − 1)/2)", "Bonferroni (α / c, c = I(I − 1)/2)"),
            tr("Scheffé (M = √[(I − 1)F], contrastes)", "Scheffé (M = √[(I − 1)F], all contrasts)")
          )
        ),
        selected = "todos"
      ),
      shiny::selectInput(
        ns("tipo_contraste"),
        tr("Contraste linear L = Σ aᵢμᵢ (Σ aᵢ = 0)", "Linear contrast L = Σ aᵢμᵢ (Σ aᵢ = 0)"),
        choices = stats::setNames(
          c("ultimo_vs_demais", "maior_menor", "otimo_scheffe"),
          c(
            tr("Último grupo vs. média dos demais", "Last group vs. average of the others"),
            tr("Maior vs. menor média observada", "Largest vs. smallest observed mean"),
            tr("Contraste maximal de Cauchy-Schwarz (Teo. 11.2.8)", "Maximal Cauchy-Schwarz contrast (Thm. 11.2.8)")
          )
        ),
        selected = "ultimo_vs_demais"
      )
    ),
    bslib::layout_columns(
      fill = FALSE,
      bslib::value_box(
        title = tr("Pares comparados (c = I(I − 1)/2)", "Compared pairs (c = I(I − 1)/2)"),
        value = shiny::textOutput(ns("vb_pares")),
        shiny::textOutput(ns("vb_pares_sub")),
        theme = "primary"
      ),
      bslib::value_box(
        title = tr("Multiplicadores críticos (gl = N − I)", "Critical multipliers (df = N − I)"),
        value = shiny::textOutput(ns("vb_mult")),
        shiny::textOutput(ns("vb_mult_sub")),
        theme = "info"
      ),
      bslib::value_box(
        title = shiny::textOutput(ns("vb_sig_titulo")),
        value = shiny::textOutput(ns("vb_sig")),
        shiny::textOutput(ns("vb_sig_sub")),
        theme = NULL
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(shiny::textOutput(ns("titulo_graf_comp"))),
        bslib::card_body(shiny::plotOutput(ns("grafico_comp"), height = "380px"))
      ),
      bslib::card(
        bslib::card_header(tr("Comparações par a par e contraste linear", "Pairwise table and linear contrast")),
        bslib::card_body(
          shiny::uiOutput(ns("tabela_comp")),
          shiny::hr(),
          shiny::uiOutput(ns("bloco_contraste"))
        )
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(texto_comparacoes_anova())
      ),
      cartao_cuidados(tr("Cuidados", "Watch out"), cuidados_comparacoes_anova())
    )
  )
}

mod_comparacoes_anova_server <- function(id, modo, anova_reativa) {
  shiny::moduleServer(id, function(input, output, session) {
    alpha_d <- shiny::reactive(input$alpha_comp) |> shiny::debounce(200)

    comp_res <- shiny::reactive({
      an <- anova_reativa()
      shiny::req(!is.null(an), is.finite(alpha_d()))
      comparacoes_multiplas_anova(an, alpha = alpha_d())
    })

    contraste_res <- shiny::reactive({
      an <- anova_reativa()
      shiny::req(!is.null(an), input$tipo_contraste, is.finite(alpha_d()))
      cfg <- construir_pesos_contraste(an, tipo = input$tipo_contraste)
      avaliar_contraste_linear(an, pesos = cfg$pesos, rotulo = cfg$rotulo, alpha = alpha_d())
    })

    output$nota_dados_comp <- shiny::renderUI({
      an <- anova_reativa()
      shiny::req(!is.null(an))
      nota_dados_ativos(an)
    })

    output$vb_pares <- shiny::renderText({
      cr <- comp_res()
      sprintf(tr("%d par(es)", "%d pair(s)"), cr$c_pares)
    })

    output$vb_pares_sub <- shiny::renderText({
      an <- anova_reativa()
      cr <- comp_res()
      if (an$k == 2L) {
        return(tr("Com I = 2 há um só par: sem inflação de FWER", "With I = 2 there is 1 pair: no FWER inflation"))
      }
      if (an$balanceado) {
        sprintf(
          tr("FWER exata sem ajuste = %s (indep.: %s)", "Exact unadjusted FWER = %s (indep.: %s)"),
          fmt_pct(cr$fwer_exata_bal, 1), fmt_pct(cr$fwer_indep, 1)
        )
      } else {
        sprintf(
          tr("FWER ref. balanceada = %s (Boole ≤ %s)", "Balanced ref. FWER = %s (Boole ≤ %s)"),
          fmt_pct(cr$fwer_exata_bal, 1), fmt_pct(cr$fwer_boole, 1)
        )
      }
    })

    output$vb_mult <- shiny::renderText({
      cr <- comp_res()
      sprintf("Tukey %s | Bonf. %s", fmt_num(cr$mult_tukey, 2), fmt_num(cr$mult_bonf, 2))
    })

    output$vb_mult_sub <- shiny::renderText({
      cr <- comp_res()
      sprintf(
        tr("t isolado = %s | Scheffé M = %s", "Unadjusted t = %s | Scheffé M = %s"),
        fmt_num(cr$mult_sem, 2), fmt_num(cr$mult_scheffe, 2)
      )
    })

    output$vb_sig_titulo <- shiny::renderText({
      sprintf(
        tr("Pares significativos (α = %s)", "Significant pairs (α = %s)"),
        fmt_pct(comp_res()$alpha, 0)
      )
    })

    output$vb_sig <- shiny::renderText({
      tab <- comp_res()$tabela
      sprintf("Tukey: %d | Bonf.: %d", sum(tab$sig_tukey), sum(tab$sig_bonf))
    })

    output$vb_sig_sub <- shiny::renderText({
      tab <- comp_res()$tabela
      sprintf(
        tr("Sem ajuste: %d | Scheffé: %d", "Unadjusted: %d | Scheffé: %d"),
        sum(tab$sig_sem), sum(tab$sig_scheffe)
      )
    })

    output$titulo_graf_comp <- shiny::renderText({
      niv <- fmt_pct(1 - comp_res()$alpha, 0)
      sprintf(
        tr("Intervalos de confiança de %s para diferenças par a par", "%s confidence intervals for pairwise differences"),
        niv
      )
    })

    output$grafico_comp <- shiny::renderPlot({
      cr <- comp_res()
      tab <- cr$tabela
      p <- paleta_modo(modo())
      met <- input$metodo_ic

      niveis_par <- rev(tab$par)
      rot_met <- c(
        sem = tr("t sem ajuste", "Unadjusted t"),
        tukey = "Tukey HSD",
        bonferroni = "Bonferroni",
        scheffe = "Scheffé"
      )

      montar_camada <- function(chave, col_inf, col_sup) {
        data.frame(
          par = factor(tab$par, levels = niveis_par),
          metodo = rot_met[[chave]],
          diff = tab$diff,
          inf = tab[[col_inf]],
          sup = tab[[col_sup]],
          stringsAsFactors = FALSE
        )
      }

      if (identical(met, "todos")) {
        df_ic <- purrr::list_rbind(list(
          montar_camada("sem", "sem_inf", "sem_sup"),
          montar_camada("tukey", "tukey_inf", "tukey_sup"),
          montar_camada("bonferroni", "bonf_inf", "bonf_sup"),
          montar_camada("scheffe", "scheffe_inf", "scheffe_sup")
        ))
        df_ic$metodo <- factor(df_ic$metodo, levels = unname(rot_met))
        cores_m <- cores_viridis(4L, modo())

        ggplot2::ggplot(df_ic, ggplot2::aes(x = diff, y = par, colour = metodo)) +
          ggplot2::geom_vline(xintercept = 0, colour = p$referencia, linetype = "dashed", linewidth = 0.95) +
          ggplot2::geom_errorbar(
            ggplot2::aes(xmin = inf, xmax = sup),
            width = 0.35,
            linewidth = 0.9,
            orientation = "y",
            position = ggplot2::position_dodge(width = 0.68)
          ) +
          ggplot2::geom_point(size = 2.4, position = ggplot2::position_dodge(width = 0.68)) +
          ggplot2::scale_colour_manual(values = cores_m) +
          ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
          ggplot2::labs(
            title = if (cr$c_pares == 1L) {
              tr("Com I = 2 há um só par: os quatro intervalos coincidem", "With I = 2 there is a single pair: all four intervals coincide")
            } else {
              tr("Hierarquia de larguras: t < Tukey HSD < Bonferroni e Scheffé", "Width hierarchy: t < Tukey HSD < Bonferroni and Scheffé")
            },
            x = tr("Diferença entre médias de grupo", "Difference between group means"),
            y = NULL,
            colour = NULL,
            caption = com_cores(
              tr(
                "Tracejado {referencia}: diferença nula (0). Intervalos que não cruzam 0 rejeitam igualdade.",
                "{Referencia} dashed line: zero difference (0). Intervals excluding 0 reject equality."
              ),
              modo()
            )
          ) +
          tema_grafico(modo()) +
          ggplot2::theme(legend.position = "top")
      } else {
        col_map <- switch(
          met,
          tukey = c("tukey_inf", "tukey_sup", "sig_tukey"),
          bonferroni = c("bonf_inf", "bonf_sup", "sig_bonf"),
          scheffe = c("scheffe_inf", "scheffe_sup", "sig_scheffe")
        )
        df_u <- montar_camada(met, col_map[1], col_map[2])
        df_u$sig <- ifelse(tab[[col_map[3]]], tr("Exclui 0", "Excludes 0"), tr("Contém 0", "Includes 0"))
        df_u$sig <- factor(df_u$sig, levels = c(tr("Exclui 0", "Excludes 0"), tr("Contém 0", "Includes 0")))

        ggplot2::ggplot(df_u, ggplot2::aes(x = diff, y = par, colour = sig)) +
          ggplot2::geom_vline(xintercept = 0, colour = p$referencia, linetype = "dashed", linewidth = 0.95) +
          ggplot2::geom_errorbar(ggplot2::aes(xmin = inf, xmax = sup), width = 0.25, linewidth = 1.05, orientation = "y") +
          ggplot2::geom_point(size = 3.0) +
          ggplot2::scale_colour_manual(values = c(p$destaque, p$secundario), drop = FALSE) +
          ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
          ggplot2::labs(
            title = rot_met[[met]],
            x = tr("Diferença entre médias de grupo", "Difference between group means"),
            y = NULL,
            colour = NULL,
            caption = com_cores(
              tr(
                "Barras {destaque_pl}: diferença significativa. Tracejado {referencia}: zero.",
                "{Destaque} bars: significant difference. {Referencia} dashed line: zero."
              ),
              modo()
            )
          ) +
          tema_grafico(modo()) +
          ggplot2::theme(legend.position = "top")
      }
    }, alt = shiny::reactive({
      cr <- comp_res()
      sprintf(
        tr(
          "Intervalos de confiança para %d comparações par a par: %d significativas por Tukey e %d por Bonferroni.",
          "Confidence intervals for %d pairwise comparisons: %d significant by Tukey and %d by Bonferroni."
        ),
        cr$c_pares, sum(cr$tabela$sig_tukey), sum(cr$tabela$sig_bonf)
      )
    }))

    output$tabela_comp <- shiny::renderUI({
      an <- anova_reativa()
      cr <- comp_res()
      tab <- cr$tabela
      met <- input$metodo_ic
      chave_ic <- if (identical(met, "todos")) "tukey" else met
      cols_ic <- switch(
        chave_ic,
        tukey = list(inf = tab$tukey_inf, sup = tab$tukey_sup, rot = "IC Tukey"),
        bonferroni = list(inf = tab$bonf_inf, sup = tab$bonf_sup, rot = "IC Bonf."),
        scheffe = list(inf = tab$scheffe_inf, sup = tab$scheffe_sup, rot = "IC Scheffé")
      )

      df_out <- data.frame(
        Par = tab$par,
        Diff = fmt_num(tab$diff, an$digitos),
        IC = purrr::map2_chr(cols_ic$inf, cols_ic$sup, \(a, b) fmt_ic(a, b, an$digitos)),
        PSem = fmt_p_app(tab$p_sem),
        PTukey = fmt_p_app(tab$p_tukey),
        PBonf = fmt_p_app(tab$p_bonf),
        PSch = fmt_p_app(tab$p_scheffe),
        stringsAsFactors = FALSE
      )
      names(df_out) <- c(
        tr("Par", "Pair"),
        tr("Dif.", "Diff."),
        cols_ic$rot,
        tr("p s/ aj.", "p unadj."),
        "p Tukey",
        "p Bonf.",
        "p Scheffé"
      )
      tabela_html(df_out, c("", "num", "num", "num", "num", "num", "num"))
    })

    output$bloco_contraste <- shiny::renderUI({
      an <- anova_reativa()
      ct <- contraste_res()
      niv <- fmt_pct(1 - comp_res()$alpha, 0)
      pesos_txt <- paste(
        purrr::map2_chr(an$niveis, ct$pesos, \(nm, w) sprintf("%s: %s", nm, fmt_num(w, 2))),
        collapse = " | "
      )

      shiny::tagList(
        shiny::p(class = "small fw-semibold mb-1", ct$rotulo),
        shiny::p(class = "small text-muted mb-1", paste0("aᵢ → ", pesos_txt)),
        shiny::p(
          class = "small mb-1",
          sprintf(
            tr(
              "Estimativa L̂ = %s (EP = %s, |t| = %s, SQ do contraste = %s).",
              "Estimate L̂ = %s (SE = %s, |t| = %s, contrast SS = %s)."
            ),
            fmt_num(ct$est, 2), fmt_num(ct$ep, 2), fmt_num(abs(ct$t_stat), 2), fmt_num(ct$sq_contraste, 2)
          )
        ),
        shiny::p(
          class = "small mb-0",
          sprintf_p(
            tr(
              "IC %s t planejado: %s (valor-p = %s) | IC %s Scheffé (pós-dados): %s (valor-p = %s).",
              "%s planned t CI: %s (p-value = %s) | %s Scheffé CI (post-hoc): %s (p-value = %s)."
            ),
            niv, fmt_ic(ct$ic_t[1], ct$ic_t[2], 2), fmt_p_app(ct$p_t),
            niv, fmt_ic(ct$ic_scheffe[1], ct$ic_scheffe[2], 2), fmt_p_app(ct$p_scheffe)
          )
        )
      )
    })
  })
}
