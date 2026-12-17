# =============================================================================
# Script:  mod_alem_reg.R (Para ir além: CEF, erros robustos HC0-HC3, OVB e EIV)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-17
#
# Entrada:
#   - Modo estrutural (CEF + erros-padrão de Eicker-Huber-White HC0–HC3 ou
#     identificação causal com OVB e erro clássico de medida EIV) e parâmetros
# Saída:
#   - Value boxes, gráficos (aproximação linear MMSE da CEF, cobertura Monte
#     Carlo em 1.000 réplicas, controle por faixas sob OVB / paradoxo de Simpson
#     ou atenuação por erro de medida), tabelas comparativas e cartões Entenda e
#     Cuidados
# =============================================================================

mod_alem_reg_ui <- function(id) {
  ns <- shiny::NS(id)
  cen_lista <- cenarios_alem_reg()
  escolhas_cen <- stats::setNames(names(cen_lista), purrr::map_chr(cen_lista, "rotulo"))

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 350,
      shiny::radioButtons(
        ns("modo_alem"),
        tr("Tópico de aprofundamento", "Advanced topic"),
        choices = stats::setNames(
          c("cef_hc", "ovb_eiv"),
          c(
            tr("CEF e erros robustos (HC₀–HC₃)", "CEF and robust SEs (HC₀–HC₃)"),
            tr("OVB e erro de medida", "OVB and measurement error")
          )
        ),
        selected = "cef_hc"
      ),
      shiny::conditionalPanel(
        condition = "input.modo_alem == 'cef_hc'",
        ns = ns,
        shiny::selectInput(
          ns("cenario_hc"),
          tr("Processo gerador (CEF e variância)", "Data-generating process (CEF and variance)"),
          choices = escolhas_cen,
          selected = "funil_heteroced"
        ),
        shiny::uiOutput(ns("nota_cenario_hc")),
        shiny::sliderInput(
          ns("n_hc"),
          tr("Tamanho da amostra (n)", "Sample size (n)"),
          min = 20, max = 200, value = 45, step = 5
        ),
        shiny::sliderInput(
          ns("se_hc"),
          tr("Escala de dispersão do erro", "Error spread scale"),
          min = 1.0, max = 10.0, value = 5.0, step = 0.5
        ),
        shiny::radioButtons(
          ns("vis_hc"),
          tr("Visualização", "Plot view"),
          choices = stats::setNames(
            c("dispersao_cef", "monte_carlo"),
            c(
              tr("Amostra, CEF e projeção linear MMSE", "Sample, CEF and MMSE linear projection"),
              tr("Cobertura Monte Carlo (1.000 réplicas)", "Monte Carlo coverage (1,000 replications)")
            )
          ),
          selected = "dispersao_cef"
        ),
        shiny::actionButton(
          ns("sortear_hc"),
          tr("Sortear nova amostra / réplicas", "Draw new sample / replications"),
          class = "btn-sm btn-primary mb-2"
        )
      ),
      shiny::conditionalPanel(
        condition = "input.modo_alem == 'ovb_eiv'",
        ns = ns,
        shiny::radioButtons(
          ns("tipo_vies"),
          tr("Falha de exogeneidade (SLR.4)", "Exogeneity breakdown (SLR.4)"),
          choices = stats::setNames(
            c("ovb", "eiv"),
            c(
              tr("Viés de variável omitida (OVB)", "Omitted variable bias (OVB)"),
              tr("Erro clássico de medida em X (EIV)", "Classical measurement error in X (EIV)")
            )
          ),
          selected = "ovb"
        ),
        shiny::sliderInput(
          ns("n_vies"),
          tr("Tamanho da amostra (n)", "Sample size (n)"),
          min = 30, max = 240, value = 120, step = 10
        ),
        shiny::sliderInput(
          ns("rho_vies"),
          tr("Efeito estrutural verdadeiro de X (ρ ou β)", "True structural effect of X (ρ or β)"),
          min = -3.0, max = 3.0, value = 1.5, step = 0.25
        ),
        shiny::conditionalPanel(
          condition = "input.tipo_vies == 'ovb'",
          ns = ns,
          shiny::sliderInput(
            ns("gamma_ovb"),
            tr("Efeito da omitida A sobre Y (γ)", "Effect of omitted A on Y (γ)"),
            min = -4.0, max = 4.0, value = -2.5, step = 0.25
          ),
          shiny::sliderInput(
            ns("delta_ovb"),
            tr("Inclinação auxiliar de A em X (δ_AX)", "Auxiliary slope of A on X (δ_AX)"),
            min = -1.5, max = 1.5, value = 0.8, step = 0.1
          ),
          shiny::checkboxInput(
            ns("mostrar_faixas_a"),
            tr("Destacar tercis de A (controle estatístico)", "Highlight tertiles of A (statistical control)"),
            value = TRUE
          )
        ),
        shiny::conditionalPanel(
          condition = "input.tipo_vies == 'eiv'",
          ns = ns,
          shiny::sliderInput(
            ns("sigma_delta"),
            tr("DP do erro de medida em X (σ_δ)", "Measurement-error SD in X (σ_δ)"),
            min = 0.0, max = 4.0, value = 1.8, step = 0.2
          )
        ),
        shiny::actionButton(
          ns("sortear_vies"),
          tr("Sortear nova amostra", "Draw new sample"),
          class = "btn-sm btn-primary mb-2"
        )
      )
    ),
    bslib::layout_columns(
      fill = FALSE,
      bslib::value_box(
        title = shiny::textOutput(ns("vb_a1_titulo")),
        value = shiny::textOutput(ns("vb_a1_val")),
        shiny::textOutput(ns("vb_a1_sub")),
        theme = "primary"
      ),
      bslib::value_box(
        title = shiny::textOutput(ns("vb_a2_titulo")),
        value = shiny::textOutput(ns("vb_a2_val")),
        shiny::textOutput(ns("vb_a2_sub")),
        theme = "info"
      ),
      bslib::value_box(
        title = shiny::textOutput(ns("vb_a3_titulo")),
        value = shiny::textOutput(ns("vb_a3_val")),
        shiny::textOutput(ns("vb_a3_sub")),
        theme = NULL
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(shiny::textOutput(ns("titulo_graf_alem"))),
        bslib::card_body(shiny::plotOutput(ns("grafico_alem"), height = "395px"))
      ),
      bslib::card(
        bslib::card_header(shiny::textOutput(ns("titulo_tab_alem"))),
        bslib::card_body(
          shiny::uiOutput(ns("tabela_principal_alem")),
          shiny::uiOutput(ns("bloco_secundario_alem"))
        )
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(texto_alem_reg())
      ),
      cartao_cuidados(tr("Cuidados", "Watch out"), cuidados_alem_reg())
    )
  )
}

mod_alem_reg_server <- function(id, modo) {
  shiny::moduleServer(id, function(input, output, session) {
    base_alem <- shiny::reactiveVal(gerar_base_alem())
    semente_mc <- shiny::reactiveVal(20261217L)

    shiny::observeEvent(input$sortear_hc, {
      base_alem(gerar_base_alem())
      semente_mc(semente_mc() + 1L)
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$sortear_vies, {
      base_alem(gerar_base_alem())
    }, ignoreInit = TRUE)

    n_hc_d <- shiny::reactive(input$n_hc) |> shiny::debounce(200)
    se_hc_d <- shiny::reactive(input$se_hc) |> shiny::debounce(200)
    n_vies_d <- shiny::reactive(input$n_vies) |> shiny::debounce(200)
    rho_d <- shiny::reactive(input$rho_vies) |> shiny::debounce(150)
    gamma_d <- shiny::reactive(input$gamma_ovb) |> shiny::debounce(150)
    delta_d <- shiny::reactive(input$delta_ovb) |> shiny::debounce(150)
    sdelta_d <- shiny::reactive(input$sigma_delta) |> shiny::debounce(150)

    amostra_hc <- shiny::reactive({
      shiny::req(input$cenario_hc, is.finite(n_hc_d()), is.finite(se_hc_d()))
      montar_amostra_alem(
        base_alem = base_alem(),
        cenario = input$cenario_hc,
        n = n_hc_d(),
        escala_erro = se_hc_d(),
        alpha = 0.05
      )
    })

    mc_hc <- shiny::reactive({
      shiny::req(input$cenario_hc, is.finite(n_hc_d()), is.finite(se_hc_d()))
      withr::with_seed(
        semente_mc(),
        simular_cobertura_hc(
          cenario = input$cenario_hc,
          n = n_hc_d(),
          escala_erro = se_hc_d(),
          k_rep = 1000L,
          alpha = 0.05
        )
      )
    })

    est_vies <- shiny::reactive({
      shiny::req(input$tipo_vies, is.finite(n_vies_d()), is.finite(rho_d()))
      g_uso <- if (is.finite(gamma_d())) gamma_d() else -2.5
      d_uso <- if (is.finite(delta_d())) delta_d() else 0.8
      sd_uso <- if (is.finite(sdelta_d())) sdelta_d() else 1.8
      calcular_ovb_eiv(
        base_alem = base_alem(),
        modo_vies = input$tipo_vies,
        n = n_vies_d(),
        rho_causal = rho_d(),
        gamma_omit = g_uso,
        delta_ax = d_uso,
        sigma_delta = sd_uso
      )
    })

    output$nota_cenario_hc <- shiny::renderUI({
      cen <- cenarios_alem_reg()[[input$cenario_hc]]
      shiny::req(!is.null(cen))
      shiny::p(class = "small text-muted mb-2", cen$nota)
    })

    output$vb_a1_titulo <- shiny::renderText({
      if (identical(input$modo_alem, "cef_hc")) {
        tr("Alvo populacional MMSE vs. MQO", "Population MMSE target vs. OLS")
      } else if (identical(input$tipo_vies, "ovb")) {
        tr("Inclinação curta (omitindo A)", "Short regression slope (omitting A)")
      } else {
        tr("MQO em X medido com ruído", "OLS on noisy measured X")
      }
    })

    output$vb_a1_val <- shiny::renderText({
      if (identical(input$modo_alem, "cef_hc")) {
        am <- amostra_hc()
        sprintf("β̂ = %s (β_MMSE = %s)", fmt_num(am$reg$beta_hat, 3), fmt_num(am$pop$beta_pop, 3))
      } else {
        ev <- est_vies()
        sprintf("β̂ = %s", fmt_num(ev$beta_curto, 3))
      }
    })

    output$vb_a1_sub <- shiny::renderText({
      if (identical(input$modo_alem, "cef_hc")) {
        am <- amostra_hc()
        sprintf(
          tr("EP clássico = %s | máx hᵢᵢ = %s (n = %d)", "Classic SE = %s | max hᵢᵢ = %s (n = %d)"),
          fmt_num(am$reg$ep_beta, 3), fmt_num(max(am$reg$df$h_ii), 3), am$reg$n
        )
      } else if (identical(input$tipo_vies, "ovb")) {
        ev <- est_vies()
        sprintf(
          tr("Limite teórico ρ + γ·δ_AX = %s", "Population plim ρ + γ·δ_AX = %s"),
          fmt_num(ev$alvo_plim_curto, 3)
        )
      } else {
        ev <- est_vies()
        sprintf(
          tr("Limite atenuado β·λ_rel = %s (fator = %s)", "Attenuated plim β·λ_rel = %s (factor = %s)"),
          fmt_num(ev$alvo_plim_curto, 3), fmt_pct(ev$fator_atenuacao, 1)
        )
      }
    })

    output$vb_a2_titulo <- shiny::renderText({
      if (identical(input$modo_alem, "cef_hc")) {
        tr("Erros-padrão robustos na amostra", "Sample robust standard errors")
      } else if (identical(input$tipo_vies, "ovb")) {
        tr("Regressão longa (controlando A)", "Long regression (controlling for A)")
      } else {
        tr("Correção de EIV (razão λ conhecida)", "EIV MLE correction (known ratio λ)")
      }
    })

    output$vb_a2_val <- shiny::renderText({
      if (identical(input$modo_alem, "cef_hc")) {
        reg <- amostra_hc()$reg
        sprintf("HC₂ = %s | HC₃ = %s", fmt_num(reg$ep_hc2, 3), fmt_num(reg$ep_hc3, 3))
      } else {
        ev <- est_vies()
        sprintf("β̂_corr = %s", fmt_num(ev$beta_corrigido, 3))
      }
    })

    output$vb_a2_sub <- shiny::renderText({
      if (identical(input$modo_alem, "cef_hc")) {
        reg <- amostra_hc()$reg
        sprintf(
          tr("HC₀ = %s | HC₁ = %s | máx(HC₂, MQO) = %s", "HC₀ = %s | HC₁ = %s | max(HC₂, OLS) = %s"),
          fmt_num(reg$ep_hc0, 3), fmt_num(reg$ep_hc1, 3), fmt_num(reg$ep_max_ap, 3)
        )
      } else if (identical(input$tipo_vies, "ovb")) {
        ev <- est_vies()
        sprintf(
          tr("Alvo causal verdadeiro ρ = %s (γ̂ = %s)", "True causal target ρ = %s (γ̂ = %s)"),
          fmt_num(ev$alvo_verdadeiro, 3), fmt_num(ev$gamma_hat, 3)
        )
      } else {
        ev <- est_vies()
        sprintf(
          tr("Alvo verdadeiro β = %s | MQO em ξ latente = %s", "True target β = %s | OLS on latent ξ = %s"),
          fmt_num(ev$alvo_verdadeiro, 3), fmt_num(ev$beta_latente, 3)
        )
      }
    })

    output$vb_a3_titulo <- shiny::renderText({
      if (identical(input$modo_alem, "cef_hc")) {
        if (identical(input$vis_hc, "monte_carlo")) {
          tr("Cobertura empírica do IC de 95%", "Empirical 95% CI coverage")
        } else {
          tr("Diagnóstico Breusch-Pagan e White", "Breusch-Pagan and White diagnostics")
        }
      } else if (identical(input$tipo_vies, "ovb")) {
        tr("Decomposição exata do viés (γ̂·δ̂_AX)", "Exact sample OVB term (γ̂·δ̂_AX)")
      } else {
        tr("Perda por atenuação rumo a zero", "Attenuation loss toward zero")
      }
    })

    output$vb_a3_val <- shiny::renderText({
      if (identical(input$modo_alem, "cef_hc")) {
        if (identical(input$vis_hc, "monte_carlo")) {
          tab <- mc_hc()$tabela
          sprintf(
            "MQO %s | máx %s",
            fmt_pct(tab$cobertura[tab$codigo == "ols"], 1),
            fmt_pct(tab$cobertura[tab$codigo == "max_ap"], 1)
          )
        } else {
          reg <- amostra_hc()$reg
          sprintf_p("BP p = %s", fmt_p_app(reg$p_lm_bp))
        }
      } else if (identical(input$tipo_vies, "ovb")) {
        ev <- est_vies()
        fmt_num(ev$gamma_hat * ev$delta_hat, 3)
      } else {
        ev <- est_vies()
        fmt_pct(1 - ev$fator_atenuacao, 1)
      }
    })

    output$vb_a3_sub <- shiny::renderText({
      if (identical(input$modo_alem, "cef_hc")) {
        if (identical(input$vis_hc, "monte_carlo")) {
          tab <- mc_hc()$tabela
          sprintf(
            "HC₀ %s | HC₁ %s | HC₂ %s | HC₃ %s",
            fmt_pct(tab$cobertura[tab$codigo == "hc0"], 1),
            fmt_pct(tab$cobertura[tab$codigo == "hc1"], 1),
            fmt_pct(tab$cobertura[tab$codigo == "hc2"], 1),
            fmt_pct(tab$cobertura[tab$codigo == "hc3"], 1)
          )
        } else {
          reg <- amostra_hc()$reg
          sprintf_p(
            tr("LM(BP) = %s | White LM = %s (p = %s)", "LM(BP) = %s | White LM = %s (p = %s)"),
            fmt_num(reg$lm_bp, 2), fmt_num(reg$lm_wh, 2), fmt_p_app(reg$p_lm_wh)
          )
        }
      } else if (identical(input$tipo_vies, "ovb")) {
        ev <- est_vies()
        sprintf(
          tr("β̂_curto − (β̂_longo + γ̂·δ̂_AX) = %s", "β̂_short − (β̂_long + γ̂·δ̂_AX) = %s"),
          fmt_num(ev$identidade_ovb, 4)
        )
      } else {
        ev <- est_vies()
        sprintf(
          tr("Razão de variâncias do erro λ = σ_δ²/σ_ε² = %s", "Error variance ratio λ = σ_δ²/σ_ε² = %s"),
          fmt_num(ev$lambda_eiv, 3)
        )
      }
    })

    output$titulo_graf_alem <- shiny::renderText({
      if (identical(input$modo_alem, "cef_hc")) {
        if (identical(input$vis_hc, "monte_carlo")) {
          tr("Cobertura empírica do IC de 95% para a inclinação MMSE (1.000 réplicas)", "Empirical 95% CI coverage for the MMSE slope (1,000 replications)")
        } else {
          tr("Esperança condicional E[Y | X], projeção linear MMSE e ajuste de MQO", "Conditional expectation E[Y | X], MMSE projection and OLS fit")
        }
      } else if (identical(input$tipo_vies, "ovb")) {
        tr("Viés de variável omitida e controle estatístico por faixas de A", "Omitted variable bias and statistical control across slices of A")
      } else {
        tr("Viés de atenuação por erro clássico de medida em X (EIV)", "Attenuation bias under classical measurement error in X (EIV)")
      }
    })

    output$titulo_tab_alem <- shiny::renderText({
      if (identical(input$modo_alem, "cef_hc")) {
        if (identical(input$vis_hc, "monte_carlo")) {
          tr("Desempenho em amostra finita (1.000 amostras)", "Finite-sample performance (1,000 samples)")
        } else {
          tr("Comparação de erros-padrão e testes na amostra", "Standard error comparison and tests on the sample")
        }
      } else if (identical(input$tipo_vies, "ovb")) {
        tr("Identidade algébrica de OVB (curta vs. longa)", "OVB algebraic identity (short vs. long)")
      } else {
        tr("Atenuação de MQO vs. correção de erro nas variáveis", "OLS attenuation vs. errors-in-variables correction")
      }
    })

    output$grafico_alem <- shiny::renderPlot({
      p <- paleta_modo(modo())

      if (identical(input$modo_alem, "cef_hc")) {
        if (identical(input$vis_hc, "monte_carlo")) {
          mc <- mc_hc()
          df_m <- mc$tabela
          rot_curtos <- c(
            tr("MQO clássico", "Classic OLS"),
            "White HC0",
            "MacKinnon-White HC1",
            "MacKinnon-White HC2",
            "MacKinnon-White HC3",
            tr("Regra máx(HC2, MQO)", "Rule max(HC2, OLS)")
          )
          df_m$rot_plot <- factor(rev(rot_curtos), levels = rev(rot_curtos))
          df_m$cob_plot <- rev(df_m$cobertura)
          margem_mc <- 1.96 * sqrt(0.95 * 0.05 / mc$k_rep)
          lo_x <- min(0.75, min(df_m$cob_plot) - 0.04)
          hi_x <- min(1.06, max(1.03, max(df_m$cob_plot) + 0.07))

          ggplot2::ggplot(df_m, ggplot2::aes(x = cob_plot, y = rot_plot)) +
            ggplot2::annotate(
              "rect",
              xmin = 0.95 - margem_mc, xmax = 0.95 + margem_mc,
              ymin = -Inf, ymax = Inf,
              fill = p$referencia, alpha = 0.16
            ) +
            ggplot2::geom_vline(xintercept = 0.95, colour = p$referencia, linetype = "dashed", linewidth = 0.95) +
            ggplot2::geom_segment(
              ggplot2::aes(x = lo_x, xend = cob_plot, y = rot_plot, yend = rot_plot),
              colour = p$apoio,
              linewidth = 1.1
            ) +
            ggplot2::geom_point(colour = p$destaque, size = 3.8) +
            ggplot2::geom_text(
              ggplot2::aes(x = hi_x, label = fmt_pct(cob_plot, 1)),
              hjust = 1,
              colour = p$texto,
              size = 3.8,
              fontface = "bold"
            ) +
            ggplot2::scale_x_continuous(
              limits = c(lo_x, hi_x),
              breaks = seq(0.5, 1, by = 0.05),
              labels = scales::label_percent(accuracy = 1, decimal.mark = tr(",", "."))
            ) +
            ggplot2::labs(
              title = sprintf(
                tr("n = %d | Média de b1 = %s (alvo = %s) | DP real = %s", "n = %d | Mean b1 = %s (target = %s) | True SD = %s"),
                mc$n, fmt_num(mc$media_b1, 3), fmt_num(mc$beta_pop, 3), fmt_num(mc$dp_b1, 3)
              ),
              subtitle = tr("Valores abaixo de 95% indicam intervalos estreitos demais (sobre-rejeição de H0)", "Values below 95% indicate overly narrow intervals (over-rejection of H0)"),
              x = tr("Cobertura empírica do intervalo de 95%", "Empirical 95% interval coverage"),
              y = NULL,
              caption = com_cores(
                tr(
                  "Tracejado e faixa {referencia_pl}: meta nominal de 95% (±1,4 p.p. de erro Monte Carlo).",
                  "{Referencia} dashed line and band: 95% nominal target (±1.4 pp Monte Carlo margin)."
                ),
                modo()
              )
            ) +
            tema_grafico(modo())
        } else {
          am <- amostra_hc()
          reg <- am$reg
          cv <- am$curva_cef

          ggplot2::ggplot(reg$df, ggplot2::aes(x = x, y = y)) +
            ggplot2::geom_point(colour = p$texto, size = 2.3, alpha = 0.78) +
            ggplot2::geom_line(
              data = cv,
              ggplot2::aes(x = x, y = cef),
              inherit.aes = FALSE,
              colour = p$referencia,
              linetype = "dashed",
              linewidth = 1.2
            ) +
            ggplot2::geom_line(
              data = cv,
              ggplot2::aes(x = x, y = proj_pop),
              inherit.aes = FALSE,
              colour = p$apoio,
              linetype = "dotted",
              linewidth = 1.05
            ) +
            ggplot2::geom_line(
              data = cv,
              ggplot2::aes(x = x, y = mqo_amostra),
              inherit.aes = FALSE,
              colour = p$destaque,
              linewidth = 1.2
            ) +
            ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
            ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
            ggplot2::labs(
              title = sprintf(
                tr("Inclinação MQO = %s (alvo MMSE = %s)", "OLS slope = %s (MMSE target = %s)"),
                fmt_num(reg$beta_hat, 3), fmt_num(am$pop$beta_pop, 3)
              ),
              subtitle = sprintf(
                tr("EP clássico = %s vs. HC2 = %s e HC3 = %s", "Classic SE = %s vs. HC2 = %s and HC3 = %s"),
                fmt_num(reg$ep_beta, 3), fmt_num(reg$ep_hc2, 3), fmt_num(reg$ep_hc3, 3)
              ),
              x = "X",
              y = "Y",
              caption = com_cores(
                tr(
                  "Linha cheia {destaque_f}: MQO amostral. Tracejado {referencia}: CEF E[Y|X]. Pontilhado {apoio}: projeção MMSE.",
                  "Solid {destaque}: sample OLS. {Referencia} dashed: true CEF E[Y|X]. {Apoio} dotted: MMSE projection."
                ),
                modo()
              )
            ) +
            tema_grafico(modo())
        }
      } else if (identical(input$tipo_vies, "ovb")) {
        ev <- est_vies()
        df_o <- ev$df

        if (isTRUE(input$mostrar_faixas_a)) {
          cores_f <- cores_viridis(3L, modo())
          niveis_g <- levels(df_o$grupo)
          medias_a <- purrr::map_dbl(niveis_g, \(nv) mean(df_o$auxiliar[df_o$grupo == nv]))
          df_retas_g <- data.frame(
            grupo = factor(niveis_g, levels = niveis_g),
            inter = ev$alpha_corrigido + ev$gamma_hat * medias_a,
            incl = rep(ev$beta_corrigido, length(niveis_g))
          )

          ggplot2::ggplot(df_o, ggplot2::aes(x = x, y = y, colour = grupo)) +
            ggplot2::geom_point(size = 2.35, alpha = 0.85) +
            ggplot2::geom_abline(
              data = df_retas_g,
              ggplot2::aes(intercept = inter, slope = incl, colour = grupo),
              linetype = "dashed",
              linewidth = 1.0
            ) +
            ggplot2::geom_abline(
              intercept = ev$alpha_curto,
              slope = ev$beta_curto,
              colour = p$linha,
              linewidth = 1.25
            ) +
            ggplot2::scale_colour_manual(values = cores_f) +
            ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
            ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
            ggplot2::labs(
              title = sprintf(
                tr("Inclinação curta = %s vs. controlada = %s (alvo = %s)", "Short slope = %s vs. controlled = %s (target = %s)"),
                fmt_num(ev$beta_curto, 3), fmt_num(ev$beta_corrigido, 3), fmt_num(ev$alvo_verdadeiro, 3)
              ),
              subtitle = tr("Dentro de cada tercil de A (tracejadas), recupera-se a inclinação controlada", "Within each tertile of A (dashed lines), the controlled slope emerges"),
              x = tr("Regressor X (centrado)", "Regressor X (centered)"),
              y = "Y",
              colour = NULL,
              caption = com_cores(
                tr(
                  "Linha cheia {linha_f}: regressão curta agregada (enviesada). Tracejadas: ajuste controlando A.",
                  "Solid {linha} line: pooled short regression (biased). Dashed lines: fit controlling for A."
                ),
                modo()
              )
            ) +
            tema_grafico(modo()) +
            ggplot2::theme(legend.position = "top")
        } else {
          ggplot2::ggplot(df_o, ggplot2::aes(x = x, y = y)) +
            ggplot2::geom_point(colour = p$texto, size = 2.35, alpha = 0.8) +
            ggplot2::geom_abline(intercept = 10, slope = ev$alvo_verdadeiro, colour = p$referencia, linetype = "dashed", linewidth = 1.1) +
            ggplot2::geom_abline(intercept = ev$alpha_curto, slope = ev$beta_curto, colour = p$destaque, linewidth = 1.2) +
            ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
            ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
            ggplot2::labs(
              title = sprintf(
                tr("Inclinação curta = %s vs. efeito verdadeiro = %s", "Short slope = %s vs. true effect = %s"),
                fmt_num(ev$beta_curto, 3), fmt_num(ev$alvo_verdadeiro, 3)
              ),
              x = tr("Regressor X (centrado)", "Regressor X (centered)"),
              y = "Y",
              caption = com_cores(
                tr(
                  "Linha cheia {destaque_f}: regressão curta sem A. Tracejado {referencia}: inclinação causal verdadeira.",
                  "Solid {destaque} line: short regression omitting A. {Referencia} dashed: true causal slope."
                ),
                modo()
              )
            ) +
            tema_grafico(modo())
        }
      } else {
        ev <- est_vies()
        df_e <- ev$df

        ggplot2::ggplot(df_e, ggplot2::aes(x = x, y = y)) +
          ggplot2::geom_point(colour = p$texto, size = 2.3, alpha = 0.78) +
          ggplot2::geom_abline(
            intercept = 10,
            slope = ev$alvo_verdadeiro,
            colour = p$referencia,
            linetype = "dashed",
            linewidth = 1.15
          ) +
          ggplot2::geom_abline(
            intercept = ev$alpha_corrigido,
            slope = ev$beta_corrigido,
            colour = p$apoio,
            linetype = "dotdash",
            linewidth = 1.05
          ) +
          ggplot2::geom_abline(
            intercept = ev$alpha_curto,
            slope = ev$beta_curto,
            colour = p$destaque,
            linewidth = 1.2
          ) +
          ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          ggplot2::labs(
            title = sprintf(
              tr("MQO = %s | EMV EIV = %s (alvo = %s)", "OLS = %s | EIV MLE = %s (target = %s)"),
              fmt_num(ev$beta_curto, 3), fmt_num(ev$beta_corrigido, 3), fmt_num(ev$alvo_verdadeiro, 3)
            ),
            subtitle = sprintf(
              tr("Confiabilidade de X = %s (erro de medida achata a inclinação rumo a zero)", "Reliability of X = %s (measurement noise flattens the slope toward zero)"),
              fmt_pct(ev$fator_atenuacao, 1)
            ),
            x = tr("X observado com erro de medida", "Observed X with measurement error"),
            y = "Y",
            caption = com_cores(
              tr(
                "Linha cheia {destaque_f}: MQO em X observado. Tracejado {referencia}: reta estrutural. Traço-ponto {apoio}: EMV EIV.",
                "Solid {destaque}: OLS on noisy X. {Referencia} dashed: structural line. {Apoio} dot-dash: EIV MLE."
              ),
              modo()
            )
          ) +
          tema_grafico(modo())
      }
    }, alt = shiny::reactive({
      if (identical(input$modo_alem, "cef_hc")) {
        am <- amostra_hc()
        sprintf(
          tr(
            "Gráfico da Aba Para ir além: inclinação MQO = %s, alvo MMSE = %s, EP clássico = %s e HC2 = %s.",
            "Going further plot: OLS slope = %s, MMSE target = %s, classic SE = %s and HC2 = %s."
          ),
          fmt_num(am$reg$beta_hat, 3), fmt_num(am$pop$beta_pop, 3), fmt_num(am$reg$ep_beta, 3), fmt_num(am$reg$ep_hc2, 3)
        )
      } else {
        ev <- est_vies()
        sprintf(
          tr(
            "Gráfico de viés estrutural (%s): inclinação ingênua = %s, corrigida = %s e alvo verdadeiro = %s.",
            "Structural bias plot (%s): naive slope = %s, corrected = %s and true target = %s."
          ),
          ev$modo, fmt_num(ev$beta_curto, 3), fmt_num(ev$beta_corrigido, 3), fmt_num(ev$alvo_verdadeiro, 3)
        )
      }
    }))

    output$tabela_principal_alem <- shiny::renderUI({
      if (identical(input$modo_alem, "cef_hc")) {
        if (identical(input$vis_hc, "monte_carlo")) {
          tab <- mc_hc()$tabela
          df_mc <- data.frame(
            Metodo = tab$metodo,
            EP = fmt_num(tab$ep_medio, 3),
            Razao = fmt_num(tab$razao_dp, 2),
            Cob = fmt_pct(tab$cobertura, 1),
            Rej = fmt_pct(tab$rejeicao, 1),
            stringsAsFactors = FALSE
          )
          names(df_mc) <- c(
            tr("Estimador de EP", "SE estimator"),
            tr("EP médio", "Mean SE"),
            tr("EP / DP", "SE / SD"),
            tr("Cob. 95%", "95% cov."),
            tr("Rej. 5%", "5% rej.")
          )
          tabela_html(df_mc, classes = c("", "num", "num", "num", "num"))
        } else {
          am <- amostra_hc()
          reg <- am$reg
          t_cr <- reg$t_crit
          eps <- c(reg$ep_beta, reg$ep_hc0, reg$ep_hc1, reg$ep_hc2, reg$ep_hc3, reg$ep_max_ap)
          nomes_ep <- c(
            tr("MQO clássico", "Classic OLS"),
            "White HC₀",
            "MacKinnon-White HC₁",
            "MacKinnon-White HC₂",
            "MacKinnon-White HC₃",
            tr("Regra máx(HC₂, MQO)", "Rule max(HC₂, OLS)")
          )
          ts_alvo <- (reg$beta_hat - am$pop$beta_pop) / eps
          ics <- purrr::map_chr(eps, \(ep) fmt_ic(reg$beta_hat - t_cr * ep, reg$beta_hat + t_cr * ep, 3))

          df_ep <- data.frame(
            Metodo = nomes_ep,
            EP = fmt_num(eps, 3),
            t_pop = fmt_num(ts_alvo, 2),
            IC = ics,
            stringsAsFactors = FALSE
          )
          names(df_ep) <- c(
            tr("Estimador de EP", "SE estimator"),
            tr("EP(β̂)", "SE(β̂)"),
            tr("t(β_MMSE)", "t(β_MMSE)"),
            tr("IC 95%", "95% CI")
          )
          tabela_html(df_ep, classes = c("", "num", "num", "num"))
        }
      } else if (identical(input$tipo_vies, "ovb")) {
        ev <- est_vies()
        df_o <- data.frame(
          Componente = c(
            tr("Efeito causal verdadeiro (ρ)", "True causal effect (ρ)"),
            tr("Viés populacional (γ·δ_AX)", "Population OVB (γ·δ_AX)"),
            tr("Limite da regressão curta (ρ + γ·δ_AX)", "Short regression plim (ρ + γ·δ_AX)"),
            tr("Inclinação curta estimada (β̂_curto)", "Estimated short slope (β̂_short)"),
            tr("Inclinação longa controlada (β̂_longo)", "Controlled long slope (β̂_long)"),
            tr("Efeito estimado de A na longa (γ̂)", "Estimated effect of A in long (γ̂)"),
            tr("Inclinação auxiliar A ~ X (δ̂_AX)", "Auxiliary slope A ~ X (δ̂_AX)"),
            tr("Produto amostral do viés (γ̂·δ̂_AX)", "Sample bias product (γ̂·δ̂_AX)")
          ),
          Valor = fmt_num(c(
            ev$alvo_verdadeiro,
            ev$vies_teorico,
            ev$alvo_plim_curto,
            ev$beta_curto,
            ev$beta_corrigido,
            ev$gamma_hat,
            ev$delta_hat,
            ev$gamma_hat * ev$delta_hat
          ), 3),
          stringsAsFactors = FALSE
        )
        names(df_o) <- c(
          tr("Componente (fórmula de OVB)", "Component (OVB formula)"),
          tr("Valor", "Value")
        )
        tabela_html(df_o, classes = c("", "num"))
      } else {
        ev <- est_vies()
        df_e <- data.frame(
          Componente = c(
            tr("Inclinação estrutural verdadeira (β)", "True structural slope (β)"),
            tr("Fator de confiabilidade σ_ξ² / (σ_ξ² + σ_δ²)", "Reliability ratio σ_ξ² / (σ_ξ² + σ_δ²)"),
            tr("Limite atenuado plim(β̂_MQO)", "Attenuated limit plim(β̂_OLS)"),
            tr("MQO em X observado com ruído (β̂_obs)", "OLS on noisy observed X (β̂_obs)"),
            tr("MQO ideal em ξ sem erro (β̂_latente)", "Benchmark OLS on true ξ (β̂_latent)"),
            tr("EMV de EIV (λ = σ_δ²/σ_ε² conhecido)", "EIV MLE (known λ = σ_δ²/σ_ε²)")
          ),
          Valor = c(
            fmt_num(ev$alvo_verdadeiro, 3),
            fmt_pct(ev$fator_atenuacao, 1),
            fmt_num(ev$alvo_plim_curto, 3),
            fmt_num(ev$beta_curto, 3),
            fmt_num(ev$beta_latente, 3),
            fmt_num(ev$beta_corrigido, 3)
          ),
          stringsAsFactors = FALSE
        )
        names(df_e) <- c(
          tr("Componente (erro clássico em X)", "Component (classical EIV)"),
          tr("Valor", "Value")
        )
        tabela_html(df_e, classes = c("", "num"))
      }
    })

    output$bloco_secundario_alem <- shiny::renderUI({
      if (identical(input$modo_alem, "cef_hc") && identical(input$vis_hc, "dispersao_cef")) {
        reg <- amostra_hc()$reg
        df_t <- data.frame(
          Teste = c(
            tr("Breusch-Pagan (û² ~ X)", "Breusch-Pagan (û² ~ X)"),
            tr("White especial (û² ~ ŷ + ŷ²)", "Special White (û² ~ ŷ + ŷ²)")
          ),
          LM = c(fmt_num(reg$lm_bp, 2), fmt_num(reg$lm_wh, 2)),
          p_lm = c(fmt_p_app(reg$p_lm_bp), fmt_p_app(reg$p_lm_wh)),
          F_stat = c(fmt_num(reg$f_bp, 2), fmt_num(reg$f_wh, 2)),
          p_f = c(fmt_p_app(reg$p_f_bp), fmt_p_app(reg$p_f_wh)),
          stringsAsFactors = FALSE
        )
        names(df_t) <- c(
          tr("Teste de heterocedasticidade", "Heteroscedasticity test"),
          "LM",
          tr("p (χ²)", "p (χ²)"),
          "F",
          tr("p (F)", "p (F)")
        )
        shiny::tagList(
          shiny::hr(),
          tabela_html(df_t, classes = c("", "num", "num", "num", "num"))
        )
      } else {
        NULL
      }
    })
  })
}
