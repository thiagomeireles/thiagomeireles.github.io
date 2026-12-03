# =============================================================================
# Script:  mod_alem_testes.R (Para ir além: múltiplos testes, FWER e FDR)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-03
#
# Entrada:
#   - Cenário dos livros ou valores livres de número de testes m, nível α,
#     fração de efeitos reais (H₁) e tamanho padronizado do efeito δ_Z
# Saída:
#   - Gráfico dos valores-p ordenados frente aos limiares sem correção, de
#     Bonferroni (FWER) e de Benjamini-Hochberg (FDR), mais decomposição
#     esperada da proporção de falsas descobertas (Agresti & Finlay, Ex. 6.8)
# =============================================================================

texto_alem_testes <- function() {
  tr(
    shiny::withMathJax(
      shiny::p(
        "O nível \\(\\alpha = 0{,}05\\) controla a probabilidade de erro tipo I de um único teste isolado. Quando um",
        "pesquisador vasculha \\(m\\) hipóteses simultâneas nas quais todas as nulas são verdadeiras, cada valor-p",
        "contínuo de uma nula simples distribui-se uniformemente em \\((0, 1)\\) pela transformação integral de probabilidade (Casella e",
        "Berger, Teorema 2.1.10, usado na prova do Teorema 8.3.27). Agresti e Finlay (seção 6.5, p. 165) fazem a",
        "conta correspondente: com 100 nulas verdadeiras, esperam-se 5 valores-p \\(\\le 0{,}05\\). Sob independência entre os",
        "\\(m\\) testes, a probabilidade de cometer ao menos um falso positivo — a taxa de erro familiar (FWER) — sobe",
        "para \\(1 - (1 - \\alpha)^m\\): com \\(\\alpha = 5\\%\\), basta testar \\(m = 20\\) variáveis irrelevantes",
        "para essa probabilidade chegar a \\(64{,}2\\%\\), e com \\(m = 100\\) ela atinge \\(99{,}4\\%\\)."
      ),
      shiny::p(
        "Para controlar a FWER no nível global \\(\\alpha\\), o procedimento de Bonferroni testa cada hipótese",
        "individual no corte mais estrito \\(\\alpha/m\\). A validade vem direto da desigualdade de Boole (Casella e",
        "Berger, seção 1.2.2, Teorema 1.2.11(b); a forma de Bonferroni é a eq. 1.2.10; ver também a seção 8.2.3,",
        "sobre testes união-interseção),",
        "\\(P(\\bigcup_{j \\in H_0} \\{P_j \\le \\alpha/m\\}) \\le \\sum_{j \\in H_0} P(P_j \\le \\alpha/m) \\le m_0(\\alpha/m) \\le \\alpha\\),",
        "sem exigir independência entre as estatísticas. No entanto, quando \\(m\\) é grande e parte das hipóteses tem",
        "efeito verdadeiro (\\(m_1 > 0\\)), dividir \\(\\alpha\\) por \\(m\\) encarece a rejeição e infla o erro tipo",
        "II. Como alternativa menos conservadora, Benjamini e Hochberg (1995) propuseram controlar a taxa de falsas",
        "descobertas (FDR, a fração esperada de falsos positivos entre as rejeições): ordenam-se os valores-p",
        "\\(P_{(1)} \\le \\dots \\le P_{(m)}\\) e rejeitam-se todos até o maior índice \\(k\\) que cruza a rampa",
        "linear \\(P_{(k)} \\le (k/m)\\alpha\\). Os autores provaram que, com testes independentes, a regra mantém",
        "\\(\\text{FDR} \\le (m_0/m)\\alpha \\le \\alpha\\). Quando todas as nulas são verdadeiras (\\(m_1 = 0\\)),",
        "controlar a FDR equivale exatamente a controlar a FWER em \\(\\alpha\\)."
      ),
      shiny::p(
        "Mesmo em estudos isolados, ignorar a proporção prévia de hipóteses com efeito real distorce a leitura da",
        "literatura publicada. Agresti e Finlay (seção 6.5, Exemplo 6.8, Figura 6.10, pp. 165–166) ilustram esse",
        "mecanismo em estudos médicos (Sterne, Smith e Cox, 2001) em que apenas \\(10\\%\\) das hipóteses têm efeito verdadeiro e os estudos",
        "têm poder moderado de \\(50\\%\\): em \\(1.000\\) testes a \\(\\alpha = 5\\%\\), somam-se \\(50\\) acertos",
        "reais (de \\(100\\) efeitos verdadeiros) e \\(45\\) erros tipo I (de \\(900\\) nulas verdadeiras), de modo",
        "que \\(45 / 95 = 47{,}4\\%\\) dos achados anunciados como \"significantes\" não passam de falsos positivos."
      ),
      shiny::p(
        class = "mb-0",
        shiny::strong("Experimente:"),
        " comece no cenário padrão (\\(m = 20\\), todas \\(H_0\\)) e mova \\(\\alpha\\) sem sortear novos dados: os",
        "valores-p permanecem fixos enquanto a linha de Bonferroni corta os falsos positivos. Em seguida, escolha o",
        "\"Sinal esparso moderado\" (\\(m = 50\\), \\(20\\%\\) com efeito real) para ver a rampa de Benjamini-Hochberg",
        "recuperar efeitos verdadeiros perdidos por Bonferroni, e abra o \"Exemplo 6.8\" para conferir os \\(47{,}4\\%\\)",
        "de falsas descobertas."
      )
    ),
    shiny::withMathJax(
      shiny::p(
        "Setting \\(\\alpha = 0.05\\) bounds the type I error probability of a single, pre-planned test. When a",
        "researcher screens \\(m\\) simultaneous hypotheses in which every null is true, each continuous p-value",
        "under a simple null follows a uniform distribution on \\((0, 1)\\) by the probability integral transformation (Casella and Berger,",
        "Theorem 2.1.10, used in the proof of Theorem 8.3.27). Agresti and Finlay (section 6.5, p. 165) make the",
        "matching count: with 100 true nulls, 5 p-values \\(\\le 0.05\\) are expected. Under independence across the",
        "\\(m\\) tests, the probability of at least one false positive — the family-wise error rate (FWER) — climbs",
        "to \\(1 - (1 - \\alpha)^m\\): at \\(\\alpha = 5\\%\\), testing \\(m = 20\\) irrelevant variables already",
        "pushes that probability to \\(64.2\\%\\), and at \\(m = 100\\) it reaches \\(99.4\\%\\)."
      ),
      shiny::p(
        "To keep FWER bounded by \\(\\alpha\\), the Bonferroni correction tests each individual hypothesis at the",
        "stricter threshold \\(\\alpha/m\\). Its validity follows directly from Boole's inequality (Casella and Berger,",
        "section 1.2.2, Theorem 1.2.11(b); the Bonferroni form is eq. 1.2.10; see also section 8.2.3 on",
        "union-intersection tests),",
        "\\(P(\\bigcup_{j \\in H_0} \\{P_j \\le \\alpha/m\\}) \\le \\sum_{j \\in H_0} P(P_j \\le \\alpha/m) \\le m_0(\\alpha/m) \\le \\alpha\\),",
        "requiring no independence assumption. Yet when \\(m\\) is large and a subset of hypotheses carries genuine",
        "signal (\\(m_1 > 0\\)), dividing \\(\\alpha\\) by \\(m\\) inflates type II errors. As a more powerful",
        "alternative, Benjamini and Hochberg (1995) proposed controlling the false discovery rate (FDR, the expected",
        "share of false positives among rejected hypotheses): order the p-values \\(P_{(1)} \\le \\dots \\le P_{(m)}\\)",
        "and reject all hypotheses up to the largest index \\(k\\) crossing the linear ramp \\(P_{(k)} \\le (k/m)\\alpha\\).",
        "They proved that, with independent tests, the rule keeps \\(\\text{FDR} \\le (m_0/m)\\alpha \\le \\alpha\\).",
        "Whenever all nulls are true (\\(m_1 = 0\\)), controlling FDR coincides with controlling FWER at \\(\\alpha\\)."
      ),
      shiny::p(
        "Even across separate studies, ignoring the prior prevalence of real effects distorts how published findings",
        "are read. Agresti and Finlay (section 6.5, Example 6.8, Figure 6.10, pp. 165–166) illustrate medical",
        "studies (Sterne, Smith and Cox, 2001) where only \\(10\\%\\) of tested hypotheses have a true effect and studies run at \\(50\\%\\) power:",
        "across \\(1{,}000\\) tests at \\(\\alpha = 5\\%\\), \\(50\\) true detections (out of \\(100\\) real effects)",
        "mix with \\(45\\) type I errors (out of \\(900\\) true nulls), meaning \\(45 / 95 = 47.4\\%\\) of reported",
        "\"discoveries\" are actually false positives."
      ),
      shiny::p(
        class = "mb-0",
        shiny::strong("Try it:"),
        " start from the default preset (\\(m = 20\\), all \\(H_0\\)) and slide \\(\\alpha\\) without redrawing: the",
        "simulated p-values stay fixed while the Bonferroni threshold removes false positives. Next, select \"Moderate",
        "sparse signal\" (\\(m = 50\\), \\(20\\%\\) true effects) to see Benjamini-Hochberg's ramp recover true",
        "effects missed by Bonferroni, and open \"Example 6.8\" to verify the \\(47.4\\%\\) false discovery share."
      )
    )
  )
}

cuidados_alem_testes <- function() {
  tr(
    list(
      "Viés de publicação e maldição do vencedor" = shiny::tagList(
        "quando periódicos ou analistas divulgam apenas resultados com valor-p ≤ 0,05 (", shiny::em("p-hacking"), " ou efeito gaveta),",
        " não só cresce a fração de erros tipo I publicados como as estimativas selecionadas tendem a superestimar a",
        " magnitude real do efeito (Agresti e Finlay, seção 6.5, Figura 6.9, pp. 164–165)."
      ),
      "Bonferroni sob dependência positiva forte" = paste(
        "como a cota de Boole soma as probabilidades marginais sem descontar interseções, estatísticas fortemente",
        "correlacionadas tornam Bonferroni conservador, reduzindo a FWER efetiva bem abaixo de α (a cota de Boole está em",
        "Casella e Berger, seção 1.2.2, Teorema 1.2.11(b))."
      ),
      "FWER vs. FDR respondem a perguntas distintas" = paste(
        "controlar a FWER (Bonferroni) é indicado quando um único falso positivo invalida a decisão regulatória ou",
        "clínica; controlar a FDR (Benjamini e Hochberg, 1995) faz mais sentido em etapas de triagem com dezenas ou",
        "centenas de candidatos."
      ),
      "Testes conjuntos em regressão múltipla" = paste(
        "para testar várias restrições lineares num mesmo modelo de regressão, Wooldridge (seção 4.5, pp. 143–150)",
        "recomenda um único teste F conjunto, já que estatísticas t isoladas podem enganar quando as variáveis são muito",
        "correlacionadas (p. 144 e pp. 148–149), em vez de olhar",
        "estatísticas t individuais uma a uma."
      )
    ),
    list(
      "Publication bias and the winner's curse" = paste(
        "when journals or analysts report only results with p-value ≤ 0.05 (p-hacking or the file-drawer problem),",
        "not only does the share of published type I errors rise, but the surviving estimates also systematically",
        "overstate true effect sizes (Agresti and Finlay, section 6.5, Figure 6.9, pp. 164–165)."
      ),
      "Bonferroni under strong positive dependence" = paste(
        "because Boole's bound adds marginal probabilities without subtracting intersections, strongly correlated test",
        "statistics make Bonferroni conservative, pushing actual FWER well below α (Boole's bound is in Casella and",
        "Berger, section 1.2.2, Theorem 1.2.11(b))."
      ),
      "FWER vs. FDR answer different questions" = paste(
        "FWER control (Bonferroni) fits confirmatory settings where a single false positive is unacceptable; FDR",
        "control (Benjamini and Hochberg, 1995) suits exploratory screening across dozens or hundreds of candidates."
      ),
      "Joint F tests in multiple regression" = paste(
        "when testing multiple linear restrictions in a regression model, Wooldridge (section 4.5, pp. 143–150)",
        "recommends a single joint F test, since separate t statistics can mislead when regressors are highly correlated",
        "(p. 144 and pp. 148–149), rather than inspecting",
        "individual t statistics one at a time."
      )
    )
  )
}

mod_alem_testes_ui <- function(id) {
  ns <- shiny::NS(id)
  pr_lista <- presets_multiplos_testes()
  escolhas_pr <- stats::setNames(names(pr_lista), purrr::map_chr(pr_lista, "rotulo"))

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 340,
      shiny::selectInput(ns("preset_mult"), tr("Cenário de partida", "Starting scenario"), choices = escolhas_pr, selected = "nulas_20"),
      shiny::uiOutput(ns("nota_preset_mult")),
      shiny::sliderInput(ns("m_testes"), tr("Número de testes simultâneos m", "Number of simultaneous tests m"), min = 2, max = 100, value = 20, step = 1),
      shiny::sliderInput(ns("alpha_mult"), tr("Nível nominal α (ou meta q de FDR)", "Nominal α (or FDR target q)"), min = 0.01, max = 0.15, value = 0.05, step = 0.01),
      shiny::sliderInput(ns("prop_h1"), tr("Fração de testes com efeito real (H₁)", "Share of tests with true effect (H₁)"), min = 0, max = 0.50, value = 0, step = 0.05),
      shiny::conditionalPanel(
        condition = "input.prop_h1 > 0",
        ns = ns,
        shiny::sliderInput(ns("delta_z"), tr("Tamanho padronizado do efeito δ_Z (sob H₁)", "Standardized effect shift δ_Z (under H₁)"), min = 1.0, max = 4.0, value = 2.0, step = 0.04)
      ),
      shiny::actionButton(ns("sim_mult"), tr("Sortear novo lote de estudos", "Draw new batch of studies"), class = "btn-sm btn-primary mt-1", icon = shiny::icon("dice"))
    ),
    bslib::layout_columns(
      fill = FALSE,
      bslib::value_box(
        title = tr("FWER teórica sem correção (nas m₀ nulas)", "Theoretical uncorrected FWER (across m₀ nulls)"),
        value = shiny::textOutput(ns("vb_fwer")),
        shiny::textOutput(ns("vb_fwer_sub")),
        theme = "primary"
      ),
      bslib::value_box(
        title = tr("Rejeições neste lote (sem | Bonf. | BH)", "Rejections in this batch (uncorr. | Bonf. | BH)"),
        value = shiny::textOutput(ns("vb_rej_lote")),
        shiny::textOutput(ns("vb_rej_lote_sub")),
        theme = "info"
      ),
      bslib::value_box(
        title = tr("Fração esperada de falsas descobertas (1.000 testes)", "Expected share of false discoveries (1,000 tests)"),
        value = shiny::textOutput(ns("vb_fdp_teo")),
        shiny::textOutput(ns("vb_fdp_teo_sub")),
        theme = NULL
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(tr("Valores-p ordenados P_(k) frente a α, Bonferroni (α/m) e Benjamini-Hochberg", "Ordered p-values P_(k) against α, Bonferroni (α/m) and Benjamini-Hochberg")),
        bslib::card_body(shiny::plotOutput(ns("grafico_mult"), height = "380px"))
      ),
      shiny::div(
        bslib::card(
          bslib::card_header(tr("Desempenho comparado no lote simulado", "Comparative performance on simulated batch")),
          bslib::card_body(shiny::uiOutput(ns("tabela_mult")))
        ),
        bslib::card(
          bslib::card_header(tr("Árvore esperada em 1.000 testes sem correção (Agresti & Finlay, Ex. 6.8)", "Expected tree across 1,000 uncorrected tests (Agresti & Finlay, Ex. 6.8)")),
          bslib::card_body(shiny::uiOutput(ns("tabela_af68")))
        )
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(texto_alem_testes())
      ),
      cartao_cuidados(tr("Cuidados", "Watch out"), cuidados_alem_testes())
    )
  )
}

mod_alem_testes_server <- function(id, modo = shiny::reactive("light")) {
  shiny::moduleServer(id, function(input, output, session) {
    m_deb <- shiny::debounce(shiny::reactive(input$m_testes), 200)

    base_estudos <- shiny::reactiveVal(gerar_base_multiplos_testes(100L))
    shiny::observeEvent(input$sim_mult, {
      base_estudos(gerar_base_multiplos_testes(100L))
    })

    aplicar_preset_mult <- function(chave) {
      pr_all <- presets_multiplos_testes()
      if (identical(chave, "livre") || is.null(pr_all[[chave]])) return(invisible(NULL))
      pr <- pr_all[[chave]]
      shiny::updateSliderInput(session, "m_testes", value = pr$m)
      shiny::updateSliderInput(session, "alpha_mult", value = pr$alpha)
      shiny::updateSliderInput(session, "prop_h1", value = pr$prop_h1)
      shiny::updateSliderInput(session, "delta_z", value = pr$delta_z)
    }

    shiny::observeEvent(input$preset_mult, ignoreInit = TRUE, {
      shiny::req(input$preset_mult)
      aplicar_preset_mult(input$preset_mult)
    })

    shiny::observeEvent(input$restaurar_preset_mult, {
      shiny::req(input$preset_mult)
      aplicar_preset_mult(input$preset_mult)
    })

    preset_mult_intacto <- function(pr) {
      dz_ok <- if (pr$prop_h1 == 0) TRUE else isTRUE(abs(input$delta_z - pr$delta_z) < 1e-6)
      isTRUE(input$m_testes == pr$m) &&
        isTRUE(abs(input$alpha_mult - pr$alpha) < 1e-6) &&
        isTRUE(abs(input$prop_h1 - pr$prop_h1) < 1e-6) &&
        dz_ok
    }

    output$nota_preset_mult <- shiny::renderUI({
      shiny::req(input$preset_mult)
      if (identical(input$preset_mult, "livre")) return(NULL)
      pr <- presets_multiplos_testes()[[input$preset_mult]]
      if (is.null(pr)) return(NULL)
      if (!preset_mult_intacto(pr)) {
        return(shiny::p(
          class = "small text-muted mb-2",
          tr("Parâmetros alterados em relação ao cenário. ", "Parameters changed from the textbook scenario. "),
          shiny::actionLink(session$ns("restaurar_preset_mult"), tr("Restaurar cenário", "Restore scenario"))
        ))
      }
      shiny::p(class = "small text-muted mb-2", pr$nota)
    })

    sim <- shiny::reactive({
      shiny::req(is.finite(m_deb()), is.finite(input$alpha_mult), is.finite(input$prop_h1))
      dz <- if (!is.null(input$delta_z) && is.finite(input$delta_z)) input$delta_z else 2.0
      avaliar_multiplos_testes(
        base_sim = base_estudos(),
        m = m_deb(),
        alpha = input$alpha_mult,
        prop_h1 = input$prop_h1,
        delta_z = dz
      )
    })

    arvore_teo <- shiny::reactive({
      s <- sim()
      decomposicao_falsas_descobertas(
        n_estudos = 1000L,
        prop_h1 = s$prop_h1,
        alpha = s$alpha,
        poder = s$poder_ind
      )
    })

    output$vb_fwer <- shiny::renderText(fmt_pct(sim()$fwer_sem_teo, 1))
    output$vb_fwer_sub <- shiny::renderText({
      s <- sim()
      sprintf(
        tr("m₀ = %d nulas | Teto Boole (Bonf.): ≤ %s", "m₀ = %d nulls | Boole bound (Bonf.): ≤ %s"),
        s$m0, fmt_pct(s$fwer_bonf_boole, 1)
      )
    })

    output$vb_rej_lote <- shiny::renderText({
      s <- sim()
      sprintf("%d | %d | %d", round(s$sem_correcao["rejeicoes"]), round(s$bonferroni["rejeicoes"]), round(s$bh["rejeicoes"]))
    })

    output$vb_rej_lote_sub <- shiny::renderText({
      s <- sim()
      sprintf(
        tr("Falsos positivos: %d | %d | %d", "False positives: %d | %d | %d"),
        round(s$sem_correcao["falsos_pos"]),
        round(s$bonferroni["falsos_pos"]),
        round(s$bh["falsos_pos"])
      )
    })

    output$vb_fdp_teo <- shiny::renderText(fmt_pct(arvore_teo()$prop_falsos_sig, 1))
    output$vb_fdp_teo_sub <- shiny::renderText({
      a <- arvore_teo()
      sprintf(
        tr("%s falsos em %s significantes (poder ind.: %s)", "%s false out of %s significant (single power: %s)"),
        fmt_num(a$falso_pos, 1), fmt_num(a$tot_sig, 1), fmt_pct(sim()$poder_ind, 0)
      )
    })

    output$grafico_mult <- shiny::renderPlot({
      s <- sim()
      pal <- paleta_modo(modo())
      df <- s$df_ord

      r_h0_ok <- tr("H0 (não rejeitada)", "True H0 (kept)")
      r_fp <- tr("H0: falso positivo (P ≤ α)", "True H0: false positive")
      r_h1 <- tr("H1 (efeito real)", "True H1 (real effect)")

      estado <- ifelse(df$eh_h1, r_h1, ifelse(df$rej_sem, r_fp, r_h0_ok))
      niveis <- if (s$m1 > 0L) c(r_h0_ok, r_fp, r_h1) else c(r_h0_ok, r_fp)
      df$estado <- factor(estado, levels = niveis)

      cores <- stats::setNames(
        c(pal$neutro, pal$referencia, pal$destaque)[seq_along(niveis)],
        niveis
      )
      formas <- stats::setNames(c(16, 17, 15)[seq_along(niveis)], niveis)

      # Escala log: em 0 a 1, α, α/m e a rampa do BH ficam espremidos nos 5% de baixo.
      # Valores-p abaixo do piso ficam presos nele para continuar visíveis.
      piso <- max(1e-6, min(s$alpha_bonf, min(df$valor_p)) / 2)
      df$valor_p_graf <- pmax(df$valor_p, piso)
      rot_log <- function(x) {
        format(x, scientific = FALSE, drop0trailing = TRUE, trim = TRUE, decimal.mark = tr(",", "."))
      }

      ggplot2::ggplot(df, ggplot2::aes(x = ordem, y = valor_p_graf)) +
        ggplot2::geom_line(ggplot2::aes(y = limiar_bh), colour = pal$apoio, linetype = "dotdash", linewidth = 0.9) +
        ggplot2::geom_hline(yintercept = s$alpha, colour = pal$referencia, linetype = "dashed", linewidth = 0.85) +
        ggplot2::geom_hline(yintercept = s$alpha_bonf, colour = pal$linha, linetype = "dotted", linewidth = 0.85) +
        ggplot2::geom_point(ggplot2::aes(colour = estado, shape = estado), size = 2.8) +
        ggplot2::scale_colour_manual(values = cores) +
        ggplot2::scale_shape_manual(values = formas) +
        ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
        ggplot2::scale_y_log10(breaks = 10^(-6:0), labels = rot_log) +
        ggplot2::coord_cartesian(ylim = c(piso, 1)) +
        ggplot2::labs(
          title = sprintf(
            tr("Falsos positivos: %d sem correção | %d Bonferroni", "False positives: %d uncorrected | %d Bonferroni"),
            round(s$sem_correcao["falsos_pos"]), round(s$bonferroni["falsos_pos"])
          ),
          subtitle = sprintf(
            tr("m = %d (%d nulas) | α = %s | α/m = %s | BH rejeita k = %d", "m = %d (%d nulls) | α = %s | α/m = %s | BH rejects k = %d"),
            s$m, s$m0, fmt_num(s$alpha, 2), fmt_num(s$alpha_bonf, 4), s$k_bh
          ),
          x = tr("Ordem do valor-p (k = 1, …, m)", "p-value rank (k = 1, …, m)"),
          y = if (identical(idioma, "en")) expression("Ordered p-value " * P[(k)] * " (log scale)") else expression("Valor-p ordenado " * P[(k)] * " (escala log)"),
          caption = com_cores(
            tr(
              "Tracejada {referencia_f}: α | Pontilhada {linha_f}: α/m (Bonferroni) | Traço-ponto {apoio_f}: rampa (k/m)α (BH)",
              "{Referencia} dashed: α | {Linha} dotted: α/m (Bonferroni) | {Apoio} dash-dot: (k/m)α ramp (BH)"
            ),
            modo()
          ),
          colour = NULL, shape = NULL
        ) +
        tema_grafico(modo()) +
        ggplot2::theme(legend.position = "top", legend.justification = "left")
    }, alt = shiny::reactive({
      s <- sim()
      sprintf(
        tr(
          "Gráfico de %d valores-p ordenados com %d nulas verdadeiras: %d falsos positivos sem correção e %d com Bonferroni.",
          "Plot of %d ordered p-values with %d true nulls: %d uncorrected false positives and %d under Bonferroni."
        ),
        s$m, s$m0, round(s$sem_correcao["falsos_pos"]), round(s$bonferroni["falsos_pos"])
      )
    }))

    output$tabela_mult <- shiny::renderUI({
      s <- sim()
      sc <- s$sem_correcao
      bf <- s$bonferroni
      bh <- s$bh

      df <- data.frame(
        Regra = c(
          tr("Sem correção (P ≤ α)", "Uncorrected (P ≤ α)"),
          tr("Bonferroni (P ≤ α/m)", "Bonferroni (P ≤ α/m)"),
          tr("Benjamini-Hochberg (FDR)", "Benjamini-Hochberg (FDR)")
        ),
        Limiar = c(
          fmt_num(s$alpha, 4),
          fmt_num(s$alpha_bonf, 4),
          fmt_num(s$corte_bh, 4)
        ),
        Rej = as.character(c(round(sc["rejeicoes"]), round(bf["rejeicoes"]), round(bh["rejeicoes"]))),
        FP = as.character(c(round(sc["falsos_pos"]), round(bf["falsos_pos"]), round(bh["falsos_pos"]))),
        VP = as.character(c(round(sc["verd_pos"]), round(bf["verd_pos"]), round(bh["verd_pos"]))),
        stringsAsFactors = FALSE
      )
      names(df) <- c(
        tr("Regra", "Rule"),
        tr("Corte efetivo", "Effective cutoff"),
        tr("Rej.", "Rej."),
        tr("Erro I", "Type I"),
        tr("Acertos H₁", "True H₁")
      )
      tabela_html(df, c("", "num", "num", "num", "num"))
    })

    output$tabela_af68 <- shiny::renderUI({
      a <- arvore_teo()
      df <- data.frame(
        Grupo = c(
          tr("Estudos sem efeito real (H₀ verdadeira)", "Studies with no real effect (H₀ true)"),
          tr("Estudos com efeito real (H₁ verdadeira)", "Studies with a real effect (H₁ true)"),
          tr("Total de resultados significantes (P ≤ α)", "Total significant results (P ≤ α)"),
          tr("Proporção de erros tipo I entre significantes", "Share of type I errors among significant")
        ),
        Esperado = c(
          sprintf(tr("%s (%s falsos positivos + %s corretos)", "%s (%s false positives + %s correct)"), fmt_num(a$sem_efeito, 0), fmt_num(a$falso_pos, 1), fmt_num(a$verd_neg, 1)),
          sprintf(tr("%s (%s detectados + %s erros II)", "%s (%s detected + %s type II)"), fmt_num(a$com_efeito, 0), fmt_num(a$verd_pos, 1), fmt_num(a$erro_ii, 1)),
          fmt_num(a$tot_sig, 1),
          fmt_pct(a$prop_falsos_sig, 1)
        ),
        stringsAsFactors = FALSE
      )
      names(df) <- c(tr("Camada (em 1.000 estudos)", "Layer (per 1,000 studies)"), tr("Contagem esperada", "Expected count"))
      tabela_html(df, c("", "num"))
    })
  })
}
