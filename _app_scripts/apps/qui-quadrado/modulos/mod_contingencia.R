# =============================================================================
# Script:  mod_contingencia.R (Aba 2: Independência, homogeneidade e ordinais)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-08
#
# Entrada:
#   - Tabelas dos livros (A&F Exs. 8.1–8.9 e Tabela 8.19; M&B Exs. 14.2 e 14.8)
#     ou sorteio 3 × 3 por desenho (independência vs. homogeneidade), visão e α
# Saída:
#   - Value boxes, mapa de resíduos padronizados zᵢⱼ / contribuições / barras
#     condicionais, tabela com χ², G², C, T, V, θ̂ ou γ̂ e cartões Entenda/Cuidados
# =============================================================================

mod_contingencia_ui <- function(id) {
  ns <- shiny::NS(id)
  pr_lista <- presets_contingencia()
  escolhas_pr <- stats::setNames(names(pr_lista), purrr::map_chr(pr_lista, "rotulo"))

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 340,
      shiny::selectInput(
        ns("preset_ct"),
        tr("Tabela dos livros ou simulação", "Textbook table or simulation"),
        choices = escolhas_pr,
        selected = "af_8_1"
      ),
      shiny::uiOutput(ns("nota_preset_ct")),
      shiny::conditionalPanel(
        condition = "input.preset_ct == 'sim_3x3'",
        ns = ns,
        shiny::radioButtons(
          ns("desenho_tab"),
          tr("Desenho da coleta", "Sampling design"),
          choices = stats::setNames(
            c("indep", "homog"),
            c(
              tr("Independência (só n fixo)", "Independence (only n fixed)"),
              tr("Homogeneidade (n/3 fixo por linha)", "Homogeneity (n/3 fixed per row)")
            )
          ),
          selected = "indep"
        ),
        shiny::sliderInput(
          ns("forca_assoc"),
          tr("Intensidade da associação", "Association strength"),
          min = 0, max = 1, value = 0.5, step = 0.1
        ),
        shiny::sliderInput(
          ns("n_tab"),
          tr("Total de observações n", "Total observations n"),
          min = 60, max = 600, value = 180, step = 30, sep = sep_milhar()
        ),
        shiny::actionButton(
          ns("sortear_ct"),
          tr("Sortear nova tabela", "Draw new table"),
          class = "btn-sm btn-primary mb-2"
        )
      ),
      shiny::radioButtons(
        ns("vis_ct"),
        tr("Gráfico exibido", "Displayed chart"),
        choices = stats::setNames(
          c("stdres", "contrib", "cond"),
          c(
            tr("Resíduos padronizados zᵢⱼ (A&F 8.3)", "Standardized residuals zᵢⱼ (A&F 8.3)"),
            tr("Contribuições (O − E)²/E para χ²", "Contributions (O − E)²/E to χ²"),
            tr("Distribuições condicionais % na linha", "Row conditional distributions (%)")
          )
        ),
        selected = "stdres"
      ),
      shiny::sliderInput(
        ns("alpha_ct"),
        tr("Nível de significância α", "Significance level α"),
        min = 0.01, max = 0.10, value = 0.05, step = 0.01
      )
    ),
    bslib::layout_columns(
      fill = FALSE,
      bslib::value_box(
        title = tr("Qui-quadrado de Pearson (χ²)", "Pearson chi-squared (χ²)"),
        value = shiny::textOutput(ns("vb_chi2_ct")),
        shiny::textOutput(ns("vb_chi2_ct_sub")),
        theme = "primary"
      ),
      bslib::value_box(
        title = shiny::textOutput(ns("vb_assoc_ct_titulo")),
        value = shiny::textOutput(ns("vb_assoc_ct")),
        shiny::textOutput(ns("vb_assoc_ct_sub")),
        theme = "info"
      ),
      bslib::value_box(
        title = shiny::textOutput(ns("vb_dec_ct_titulo")),
        value = shiny::textOutput(ns("vb_dec_ct")),
        shiny::textOutput(ns("vb_dec_ct_sub")),
        theme = NULL
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(shiny::textOutput(ns("titulo_graf_ct"))),
        bslib::card_body(shiny::plotOutput(ns("grafico_ct"), height = "370px"))
      ),
      bslib::card(
        bslib::card_header(tr("Resumo inferencial e medidas de associação", "Inferential summary and association measures")),
        bslib::card_body(
          shiny::uiOutput(ns("tabela_ct")),
          shiny::hr(),
          shiny::uiOutput(ns("texto_desenho"))
        )
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(texto_contingencia())
      ),
      cartao_cuidados(tr("Cuidados", "Watch out"), cuidados_contingencia())
    )
  )
}

mod_contingencia_server <- function(id, modo = shiny::reactive("light")) {
  shiny::moduleServer(id, function(input, output, session) {
    forca_d <- shiny::reactive(input$forca_assoc) |> shiny::debounce(200)
    n_tab_d <- shiny::reactive(input$n_tab) |> shiny::debounce(200)

    mat_sim <- shiny::reactive({
      input$sortear_ct
      shiny::req(identical(input$preset_ct, "sim_3x3"), is.finite(forca_d()), is.finite(n_tab_d()), input$desenho_tab)
      sortear_tabela(n = n_tab_d(), forca = forca_d(), desenho = input$desenho_tab)
    })

    desenho_ativo <- shiny::reactive({
      pr <- presets_contingencia()[[input$preset_ct]]
      shiny::req(!is.null(pr))
      if (isTRUE(pr$simulado)) input$desenho_tab else pr$desenho
    })

    res <- shiny::reactive({
      shiny::req(input$preset_ct, is.finite(input$alpha_ct))
      pr <- presets_contingencia()[[input$preset_ct]]
      shiny::req(!is.null(pr))
      m_uso <- if (isTRUE(pr$simulado)) mat_sim() else pr$mat
      calcular_contingencia(
        mat = m_uso,
        linhas = pr$linhas,
        colunas = pr$colunas,
        ordinal = pr$ordinal,
        alpha = input$alpha_ct
      )
    })

    output$nota_preset_ct <- shiny::renderUI({
      pr <- presets_contingencia()[[input$preset_ct]]
      shiny::req(!is.null(pr))
      shiny::p(class = "small text-muted mb-2", pr$nota)
    })

    output$vb_chi2_ct <- shiny::renderText({
      r <- res()
      sprintf_p("%s (%s = %d)", fmt_num(r$chi2, 2), tr("gl", "df"), r$gl)
    })

    output$vb_chi2_ct_sub <- shiny::renderText({
      r <- res()
      sprintf_p("G² = %s | %s = %s", fmt_num(r$g2, 2), tr("valor-p", "p-value"), fmt_p_app(r$valor_p))
    })

    output$vb_assoc_ct_titulo <- shiny::renderText({
      r <- res()
      if (r$ordinal) {
        tr("Gamma ordinal (γ̂)", "Ordinal gamma (γ̂)")
      } else if (r$r == 2L && r$s == 2L) {
        tr("Razão de chances (θ̂) e V", "Odds ratio (θ̂) and V")
      } else {
        tr("Força nominal (V, C e T)", "Nominal strength (V, C and T)")
      }
    })

    output$vb_assoc_ct <- shiny::renderText({
      r <- res()
      if (r$ordinal && !is.null(r$gamma)) {
        sprintf_p("γ̂ = %s", fmt_num(r$gamma$gamma, 3))
      } else if (r$r == 2L && r$s == 2L) {
        sprintf_p("θ̂ = %s | V = %s", fmt_num(r$or_2x2, 2), fmt_num(r$cramer_v, 3))
      } else {
        sprintf_p("V = %s", fmt_num(r$cramer_v, 3))
      }
    })

    output$vb_assoc_ct_sub <- shiny::renderText({
      r <- res()
      if (r$ordinal && !is.null(r$gamma)) {
        sprintf_p("z = %s | %s = %s", fmt_num(r$gamma$z_stat, 2), tr("valor-p ordinal", "ordinal p-value"), fmt_p_app(r$gamma$valor_p))
      } else {
        sprintf_p("C = %s | T = %s", fmt_num(r$coef_c, 3), fmt_num(r$coef_t, 3))
      }
    })

    output$vb_dec_ct_titulo <- shiny::renderText({
      sprintf_p(tr("Decisão χ² (α = %s)", "χ² decision (α = %s)"), fmt_pct(input$alpha_ct, 0))
    })

    output$vb_dec_ct <- shiny::renderText({
      if (res()$rejeita) tr("Rejeitar H₀", "Reject H₀") else tr("Não rejeitar H₀", "Do not reject H₀")
    })

    output$vb_dec_ct_sub <- shiny::renderText({
      r <- res()
      sprintf_p(
        tr("máx |zᵢⱼ| = %s | menor Eᵢⱼ = %s", "max |zᵢⱼ| = %s | min Eᵢⱼ = %s"),
        fmt_num(r$max_stdres, 2), fmt_num(r$min_esp, 1)
      )
    })

    output$titulo_graf_ct <- shiny::renderText({
      switch(
        input$vis_ct,
        stdres = tr("Resíduos padronizados zᵢⱼ por célula (Agresti e Finlay, seção 8.3)", "Cell standardized residuals zᵢⱼ (Agresti & Finlay, section 8.3)"),
        contrib = tr("Contribuição (Oᵢⱼ − Eᵢⱼ)² / Eᵢⱼ de cada célula para χ²", "Each cell's (Oᵢⱼ − Eᵢⱼ)² / Eᵢⱼ contribution to χ²"),
        cond = tr("Distribuição condicional na linha P(Y = j | X = i)", "Row conditional distribution P(Y = j | X = i)")
      )
    })

    output$grafico_ct <- shiny::renderPlot({
      r <- res()
      pr <- presets_contingencia()[[input$preset_ct]]
      g <- r$grade
      p <- paleta_modo(modo())

      if (identical(input$vis_ct, "cond")) {
        g$linha <- factor(g$linha, levels = pr$linhas)
        g$coluna <- factor(g$coluna, levels = pr$colunas)
        cores_col <- cores_viridis(length(pr$colunas), modo = modo())

        return(
          ggplot2::ggplot(g, ggplot2::aes(x = linha, y = 100 * prop_linha, fill = coluna)) +
            ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.75), width = 0.68) +
            ggplot2::scale_fill_manual(values = cores_col) +
            ggplot2::scale_y_continuous(labels = \(v) paste0(fmt_num(v, 0), "%")) +
            ggplot2::labs(
              title = sprintf_p(
                "χ² = %s | %s = %d | %s = %s",
                fmt_num(r$chi2, 2), tr("gl", "df"), r$gl, tr("valor-p", "p-value"), fmt_p_app(r$valor_p)
              ),
              x = pr$rot_linha,
              y = tr("Percentual na linha (%)", "Row percentage (%)"),
              fill = NULL,
              caption = tr(
                "Sob independência ou homogeneidade, os perfis percentuais das linhas seriam paralelos",
                "Under independence or homogeneity, row percentage profiles would match across groups"
              )
            ) +
            tema_grafico(modo()) +
            ggplot2::theme(legend.position = "top")
        )
      }

      g$linha <- factor(g$linha, levels = rev(pr$linhas))
      g$coluna <- factor(g$coluna, levels = pr$colunas)

      if (identical(input$vis_ct, "stdres")) {
        lim_z <- max(2.5, max(abs(g$stdres), na.rm = TRUE))
        g$rotulo <- sprintf_p("O=%s (%s)\nE=%s\nz=%s", fmt_num(g$obs, 0), fmt_pct(g$prop_linha, 1), fmt_num(g$esp, 1), fmt_num(g$stdres, 2))
        pal_div <- scales::div_gradient_pal(low = p$referencia, mid = p$fundo, high = p$destaque)
        cores_tile <- pal_div((g$stdres + lim_z) / (2 * lim_z))
        g$cor_texto <- cor_texto_sobre(cores_tile)

        return(
          ggplot2::ggplot(g, ggplot2::aes(x = coluna, y = linha, fill = stdres)) +
            ggplot2::geom_tile(colour = p$fundo, linewidth = 1.2) +
            ggplot2::geom_text(ggplot2::aes(label = rotulo, colour = cor_texto), fontface = "bold", size = 3.55, lineheight = 0.95) +
            ggplot2::scale_colour_identity() +
            ggplot2::scale_fill_gradient2(
              low = p$referencia,
              mid = p$fundo,
              high = p$destaque,
              midpoint = 0,
              limits = c(-lim_z, lim_z)
            ) +
            ggplot2::labs(
              title = sprintf_p(
                "χ² = %s | %s = %d | %s = %s",
                fmt_num(r$chi2, 2), tr("gl", "df"), r$gl, tr("valor-p", "p-value"), fmt_p_app(r$valor_p)
              ),
              x = pr$rot_coluna,
              y = pr$rot_linha,
              caption = com_cores(
                tr(
                  "Célula {destaque_f}: O > E (z > 0) | {Referencia_f}: O < E (z < 0) | |z| > 2 sugere desvio, |z| > 3 evidência forte",
                  "{Destaque} cell: O > E (z > 0) | {Referencia}: O < E (z < 0) | |z| > 2 flags departure, |z| > 3 strong evidence"
                ),
                modo()
              )
            ) +
            tema_grafico(modo()) +
            ggplot2::theme(panel.grid.major = ggplot2::element_blank())
        )
      }

      teto_c <- max(1e-6, max(g$contrib, na.rm = TRUE))
      g$rotulo <- sprintf_p("O=%s\nE=%s\nc=%s", fmt_num(g$obs, 0), fmt_num(g$esp, 1), fmt_num(g$contrib, 2))
      pal_seq <- scales::seq_gradient_pal(low = p$fundo, high = p$destaque)
      g$cor_texto <- cor_texto_sobre(pal_seq(pmin(1, pmax(0, g$contrib / teto_c))))

      ggplot2::ggplot(g, ggplot2::aes(x = coluna, y = linha, fill = contrib)) +
        ggplot2::geom_tile(colour = p$fundo, linewidth = 1.2) +
        ggplot2::geom_text(ggplot2::aes(label = rotulo, colour = cor_texto), fontface = "bold", size = 3.65, lineheight = 0.95) +
        ggplot2::scale_colour_identity() +
        ggplot2::scale_fill_gradient(low = p$fundo, high = p$destaque, limits = c(0, teto_c)) +
        ggplot2::labs(
          title = sprintf_p(
            "χ² = %s | %s = %d | %s = %s",
            fmt_num(r$chi2, 2), tr("gl", "df"), r$gl, tr("valor-p", "p-value"), fmt_p_app(r$valor_p)
          ),
          x = pr$rot_coluna,
          y = pr$rot_linha,
          caption = com_cores(
            tr(
              "Intensidade {destaque_f} mostra c = (O − E)² / E em cada célula (soma = χ²)",
              "{Destaque} shading shows c = (O − E)² / E in each cell (sum = χ²)"
            ),
            modo()
          )
        ) +
        tema_grafico(modo()) +
        ggplot2::theme(panel.grid.major = ggplot2::element_blank())
    }, alt = shiny::reactive({
      r <- res()
      sprintf_p(
        tr(
          "Gráfico de tabela de contingência %d por %d com n igual a %s, qui-quadrado igual a %s e valor-p igual a %s.",
          "Contingency table chart (%d by %d) with n equal to %s, chi-squared equal to %s and p-value equal to %s."
        ),
        r$r, r$s, fmt_num(r$n, 0), fmt_num(r$chi2, 2), fmt_p_app(r$valor_p)
      )
    }))

    output$tabela_ct <- shiny::renderUI({
      r <- res()
      medidas <- c(
        "χ² (Pearson)",
        tr("G² (razão de verossimilhanças)", "G² (likelihood ratio)"),
        tr("Graus de liberdade (r − 1)(s − 1)", "Degrees of freedom (r − 1)(s − 1)"),
        tr("Valor-p (χ²)", "p-value (χ²)"),
        tr("C de contingência (M&B eq. 4.5)", "Contingency C (M&B eq. 4.5)"),
        tr("T de M&B (eq. 4.6)", "M&B's T (eq. 4.6)"),
        tr("V de Cramér (1946)", "Cramér's V (1946)"),
        tr("Menor frequência esperada Eᵢⱼ", "Smallest expected count Eᵢⱼ")
      )
      valores <- c(
        fmt_num(r$chi2, 3),
        fmt_num(r$g2, 3),
        as.character(r$gl),
        fmt_p_app(r$valor_p),
        sprintf_p("%s (%s %s)", fmt_num(r$coef_c, 3), tr("máx.", "max"), fmt_num(r$c_max, 3)),
        sprintf_p("%s (%s %s)", fmt_num(r$coef_t, 3), tr("máx.", "max"), fmt_num(r$t_max, 3)),
        fmt_num(r$cramer_v, 3),
        fmt_num(r$min_esp, 2)
      )

      if (r$r == 2L && r$s == 2L) {
        medidas <- c(medidas, tr("Razão de chances θ̂ (2 × 2)", "Odds ratio θ̂ (2 × 2)"))
        valores <- c(valores, fmt_num(r$or_2x2, 3))
      }

      if (r$ordinal && !is.null(r$gamma)) {
        medidas <- c(
          medidas,
          tr("Pares concordantes (C) e discordantes (D)", "Concordant (C) and discordant (D) pairs"),
          tr("Gamma ordinal γ̂ (IC 1 − α)", "Ordinal gamma γ̂ (1 − α CI)"),
          tr("Teste z ordinal (H₀: γ = 0)", "Ordinal z test (H₀: γ = 0)")
        )
        valores <- c(
          valores,
          sprintf_p("C = %s | D = %s", fmt_num(r$gamma$c_pares, 0), fmt_num(r$gamma$d_pares, 0)),
          sprintf_p("%s %s", fmt_num(r$gamma$gamma, 3), fmt_ic(r$gamma$ic[1], r$gamma$ic[2], 3)),
          sprintf_p("z = %s (p = %s)", fmt_num(r$gamma$z_stat, 2), fmt_p_app(r$gamma$valor_p))
        )
      }

      df <- data.frame(Medida = medidas, Valor = valores, stringsAsFactors = FALSE)
      names(df) <- c(tr("Medida", "Measure"), tr("Valor", "Value"))
      tabela_html(df, c("", "num"))
    })

    output$texto_desenho <- shiny::renderUI({
      r <- res()
      des <- desenho_ativo()
      txt_des <- if (identical(des, "indep")) {
        tr(
          "Leitura pelo desenho (independência): H₀ afirma que as duas variáveis são independentes na população, com uma única amostra de tamanho n e ambas as margens aleatórias.",
          "Design reading (independence): H₀ states that the two variables are independent in the population, from a single sample of size n with both margins random."
        )
      } else {
        tr(
          "Leitura pelo desenho (homogeneidade): H₀ afirma que todas as subpopulações (linhas) têm a mesma distribuição nas colunas; os totais de linha foram fixados pela amostragem.",
          "Design reading (homogeneity): H₀ states that all subpopulations (rows) share the same distribution across columns; row totals were fixed by the sampling design."
        )
      }

      aviso_e <- if (r$n_esp_menor_5 > 0) {
        shiny::p(
          class = "small text-danger fw-semibold mb-1",
          sprintf_p(
            tr(
              "Atenção: %d células têm Eᵢⱼ < 5 (menor Eᵢⱼ = %s). A aproximação χ² pode perder precisão.",
              "Warning: %d cells have Eᵢⱼ < 5 (smallest Eᵢⱼ = %s). The χ² approximation may lose accuracy."
            ),
            r$n_esp_menor_5, fmt_num(r$min_esp, 2)
          )
        )
      } else {
        NULL
      }

      shiny::tagList(aviso_e, shiny::p(class = "small mb-0", txt_des))
    })
  })
}
