# =============================================================================
# Script:  mod_ks_corr.R (Aba 3: Kolmogorov-Smirnov e correlação linear)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-08
#
# Entrada:
#   - Presets dos livros (M&B Exs. 14.6, 14.8, 14.9 e 4.4) ou amostras simuladas
#     com preservação de base ao variar n e ρ, hipótese nula ρ₀ e nível α
# Saída:
#   - Gráficos Fₑ(x) vs. F₀(x) / Q-Q normal e dispersão com reta de MQO (ou curva
#     de ξ de Fisher), tabelas completas e cartões Entenda e Cuidados
# =============================================================================

mod_ks_corr_ui <- function(id) {
  ns <- shiny::NS(id)
  pr_ks <- presets_ks()
  escolhas_ks <- stats::setNames(names(pr_ks), purrr::map_chr(pr_ks, "rotulo"))
  pr_corr <- presets_correlacao()
  escolhas_corr <- stats::setNames(names(pr_corr), purrr::map_chr(pr_corr, "rotulo"))

  shiny::tagList(
    bslib::card(
      full_screen = TRUE,
      class = "mb-3",
      bslib::card_header(
        tr(
          "1. Teste de aderência de Kolmogorov-Smirnov (Morettin e Bussab, seção 14.6)",
          "1. Kolmogorov-Smirnov goodness-of-fit test (Morettin & Bussab, section 14.6)"
        )
      ),
      bslib::card_body(
        bslib::layout_columns(
          col_widths = bslib::breakpoints(sm = 12, lg = c(3, 5, 4)),
          shiny::div(
            shiny::selectInput(ns("preset_ks"), tr("Dados ou população", "Data or population"), choices = escolhas_ks, selected = "mb_14_6"),
            shiny::uiOutput(ns("nota_preset_ks")),
            shiny::conditionalPanel(
              condition = "input.preset_ks != 'mb_14_6'",
              ns = ns,
              shiny::sliderInput(ns("n_ks"), tr("Tamanho da amostra n", "Sample size n"), min = 15, max = 120, value = 40, step = 5),
              shiny::actionButton(ns("sim_ks"), tr("Sortear amostra", "Draw sample"), class = "btn-sm btn-primary mb-2")
            ),
            shiny::radioButtons(
              ns("vis_ks"),
              tr("Gráfico", "Plot"),
              choices = stats::setNames(
                c("ecdf", "qq"),
                c(tr("Escada Fₑ vs. F₀ (D)", "ECDF Fₑ vs. F₀ (D)"), tr("Gráfico Q-Q normal", "Normal Q-Q plot"))
              ),
              selected = "ecdf",
              inline = TRUE
            ),
            shiny::sliderInput(ns("alpha_ks"), tr("Nível α (K-S)", "Level α (K-S)"), min = 0.01, max = 0.10, value = 0.05, step = 0.01)
          ),
          shiny::plotOutput(ns("grafico_ks"), height = "340px"),
          shiny::div(
            shiny::uiOutput(ns("tabela_ks")),
            shiny::hr(),
            shiny::uiOutput(ns("leitura_ks"))
          )
        )
      )
    ),
    bslib::card(
      full_screen = TRUE,
      class = "mb-3",
      bslib::card_header(
        tr(
          "2. Correlação linear: teste t para ρ = 0 e transformação ξ de Fisher (Morettin e Bussab, seção 14.5)",
          "2. Linear correlation: t test for ρ = 0 and Fisher's ξ transform (Morettin & Bussab, section 14.5)"
        )
      ),
      bslib::card_body(
        bslib::layout_columns(
          col_widths = bslib::breakpoints(sm = 12, lg = c(3, 5, 4)),
          shiny::div(
            shiny::selectInput(ns("preset_corr"), tr("Exemplo ou simulação", "Example or simulation"), choices = escolhas_corr, selected = "mb_14_9"),
            shiny::uiOutput(ns("nota_preset_corr")),
            shiny::conditionalPanel(
              condition = "input.preset_corr == 'sim_biv'",
              ns = ns,
              shiny::sliderInput(ns("rho_c"), tr("Correlação verdadeira ρ", "True correlation ρ"), min = -0.80, max = 0.80, value = 0.35, step = 0.05)
            ),
            shiny::conditionalPanel(
              condition = "input.preset_corr == 'sim_biv' || input.preset_corr == 'sim_parabola'",
              ns = ns,
              shiny::sliderInput(ns("n_c"), tr("Tamanho da amostra n", "Sample size n"), min = 10, max = 120, value = 30, step = 5),
              shiny::actionButton(ns("sim_c"), tr("Sortear amostra", "Draw sample"), class = "btn-sm btn-primary mb-2")
            ),
            shiny::sliderInput(ns("rho0_c"), tr("Valor nulo ρ₀ (H₀: ρ = ρ₀)", "Null value ρ₀ (H₀: ρ = ρ₀)"), min = -0.70, max = 0.70, value = 0.00, step = 0.05),
            shiny::sliderInput(ns("alpha_c"), tr("Nível α (correlação)", "Level α (correlation)"), min = 0.01, max = 0.10, value = 0.05, step = 0.01)
          ),
          shiny::plotOutput(ns("grafico_corr"), height = "340px"),
          shiny::div(
            shiny::uiOutput(ns("tabela_corr")),
            shiny::hr(),
            shiny::uiOutput(ns("leitura_corr"))
          )
        )
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(texto_ks_corr())
      ),
      cartao_cuidados(tr("Cuidados", "Watch out"), cuidados_ks_corr())
    )
  )
}

mod_ks_corr_server <- function(id, modo = shiny::reactive("light")) {
  shiny::moduleServer(id, function(input, output, session) {
    n_ks_d <- shiny::reactive(input$n_ks) |> shiny::debounce(200)
    n_c_d <- shiny::reactive(input$n_c) |> shiny::debounce(200)
    rho_c_d <- shiny::reactive(input$rho_c) |> shiny::debounce(200)

    base_ks <- shiny::reactive({
      input$sim_ks
      pr <- presets_ks()[[input$preset_ks]]
      shiny::req(!is.null(pr), isTRUE(pr$simulado))
      gerar_base_ks(n_max = 120L, dist_real = pr$dist)
    })

    ks_res <- shiny::reactive({
      shiny::req(input$preset_ks, is.finite(input$alpha_ks))
      pr <- presets_ks()[[input$preset_ks]]
      shiny::req(!is.null(pr))
      x_uso <- if (isTRUE(pr$simulado)) {
        shiny::req(is.finite(n_ks_d()))
        base_ks()[seq_len(as.integer(n_ks_d()))]
      } else {
        pr$x
      }
      calcular_ks_amostra(x = x_uso, media0 = pr$media0, dp0 = pr$dp0, alpha = input$alpha_ks)
    })

    output$nota_preset_ks <- shiny::renderUI({
      pr <- presets_ks()[[input$preset_ks]]
      shiny::req(!is.null(pr))
      shiny::p(class = "small text-muted mb-2", pr$nota)
    })

    output$grafico_ks <- shiny::renderPlot({
      r <- ks_res()
      p <- paleta_modo(modo())
      rot_f0 <- sprintf_p("N(%s, %s²)", fmt_num(r$media0, 0), fmt_num(r$dp0, 0))

      if (identical(input$vis_ks, "qq")) {
        return(
          ggplot2::ggplot(r$qq_df, ggplot2::aes(x = q_teo, y = x_ord)) +
            ggplot2::geom_abline(intercept = 0, slope = 1, colour = p$referencia, linetype = "dashed", linewidth = 0.95) +
            ggplot2::geom_point(colour = p$destaque, size = 2.4, alpha = 0.9) +
            ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
            ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
            ggplot2::labs(
              title = sprintf_p(tr("Q-Q contra %s (n = %d)", "Q-Q against %s (n = %d)"), rot_f0, r$n),
              x = tr("Quantis teóricos de F0", "Theoretical quantiles of F0"),
              y = tr("Estatísticas de ordem x(i)", "Order statistics x(i)"),
              caption = com_cores(
                tr(
                  "Pontos {destaque_pl}: x(i) contra o quantil (i − 0,5)/n de F0 | Tracejada {referencia_f}: identidade y = x",
                  "{Destaque} points: x(i) against the (i − 0.5)/n quantile of F0 | {Referencia} dashed: identity line y = x"
                ),
                modo()
              )
            ) +
            tema_grafico(modo())
        )
      }

      x_rng <- range(r$df$x)
      margem <- max(0.35 * r$dp0, 0.12 * diff(x_rng))
      xs_curva <- seq(x_rng[1] - margem, x_rng[2] + margem, length.out = 300L)
      df_curva <- data.frame(x = xs_curva, f0 = stats::pnorm(xs_curva, mean = r$media0, sd = r$dp0), stringsAsFactors = FALSE)
      df_escada <- data.frame(
        x = c(x_rng[1] - margem, r$df$x, x_rng[2] + margem),
        fe = c(0, r$df$fe, 1),
        stringsAsFactors = FALSE
      )

      ggplot2::ggplot() +
        ggplot2::geom_line(data = df_curva, ggplot2::aes(x = x, y = f0), colour = p$secundario, linetype = "dashed", linewidth = 0.95) +
        ggplot2::geom_step(data = df_escada, ggplot2::aes(x = x, y = fe), colour = p$destaque, linewidth = 1.0) +
        ggplot2::geom_segment(
          data = data.frame(x = r$x_max, y0 = r$y_ini, y1 = r$y_fim),
          ggplot2::aes(x = x, xend = x, y = y0, yend = y1),
          colour = p$referencia, linewidth = 1.35
        ) +
        ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
        ggplot2::scale_y_continuous(limits = c(0, 1.03), labels = rotulos_eixo()) +
        ggplot2::labs(
          title = sprintf_p("D = %s | %s = %s", fmt_num(r$d_stat, 4), tr("valor-p", "p-value"), fmt_p_app(r$valor_p)),
          x = "x",
          y = "F(x)",
          caption = com_cores(
            tr(
              "Escada {destaque_f}: Fe(x) | Tracejada: %s | Segmento {referencia}: D em x = %s",
              "{Destaque} step: Fe(x) | Dashed: %s | {Referencia} segment: D at x = %s"
            ),
            modo()
          ) |> sprintf_p(rot_f0, fmt_num(r$x_max, 2))
        ) +
        tema_grafico(modo())
    }, alt = shiny::reactive({
      r <- ks_res()
      sprintf_p(
        tr(
          "Gráfico do teste de Kolmogorov-Smirnov com n igual a %d: estatística D igual a %s e valor-p igual a %s.",
          "Kolmogorov-Smirnov plot with n equal to %d: statistic D equals %s and p-value equals %s."
        ),
        r$n, fmt_num(r$d_stat, 4), fmt_p_app(r$valor_p)
      )
    }))

    output$tabela_ks <- shiny::renderUI({
      r <- ks_res()
      df <- data.frame(
        Medida = c(
          tr("Tamanho da amostra n", "Sample size n"),
          tr("D = sup |Fₑ − F₀| (2 lados do salto)", "D = sup |Fₑ − F₀| (both step sides)"),
          tr("D no topo i/n (eq. 14.10 de M&B)", "Top-of-step D at i/n (M&B eq. 14.10)"),
          sprintf_p(tr("Valor crítico aprox. (α = %s)", "Approx. critical value (α = %s)"), fmt_pct(input$alpha_ks, 0)),
          tr("Valor-p (ks.test)", "p-value (ks.test)")
        ),
        Valor = c(
          as.character(r$n),
          fmt_num(r$d_stat, 4),
          fmt_num(r$d_mb, 4),
          fmt_num(r$d_crit, 3),
          fmt_p_app(r$valor_p)
        ),
        stringsAsFactors = FALSE
      )
      names(df) <- c(tr("Quantidade", "Quantity"), tr("Valor", "Value"))
      tabela_html(df, c("", "num"))
    })

    output$leitura_ks <- shiny::renderUI({
      r <- ks_res()
      dec <- if (r$rejeita) tr("Rejeita-se F₀", "F₀ is rejected") else tr("Não se rejeita F₀", "F₀ is not rejected")
      shiny::p(
        class = "small mb-0",
        sprintf_p(
          tr(
            "%s ao nível %s: o maior afastamento vertical (%s) ocorre em x = %s.",
            "%s at the %s level: the largest vertical gap (%s) occurs at x = %s."
          ),
          dec, fmt_pct(input$alpha_ks, 0), fmt_num(r$d_stat, 4), fmt_num(r$x_max, 2)
        )
      )
    })

    shiny::observeEvent(input$preset_corr, {
      pr <- presets_correlacao()[[input$preset_corr]]
      if (is.null(pr)) return()
      shiny::updateSliderInput(session, "rho0_c", value = pr$rho0)
    }, ignoreInit = TRUE)

    base_corr <- shiny::reactive({
      input$sim_c
      gerar_base_corr(n_max = 120L)
    })

    corr_res <- shiny::reactive({
      shiny::req(input$preset_corr, is.finite(input$rho0_c), is.finite(input$alpha_c))
      pr <- presets_correlacao()[[input$preset_corr]]
      shiny::req(!is.null(pr))

      if (identical(pr$tipo, "resumo")) {
        return(calcular_corr_resumo(r = pr$r, n = pr$n, rho0 = input$rho0_c, alpha = input$alpha_c))
      }

      if (identical(pr$tipo, "dados")) {
        return(calcular_corr_teste(x = pr$x, y = pr$y, rho0 = input$rho0_c, alpha = input$alpha_c))
      }

      shiny::req(is.finite(n_c_d()))
      rho_uso <- if (identical(pr$cenario, "linear")) {
        shiny::req(is.finite(rho_c_d()))
        rho_c_d()
      } else {
        0
      }
      am <- construir_amostra_corr(base_corr(), n = n_c_d(), rho_real = rho_uso, cenario = pr$cenario)
      calcular_corr_teste(x = am$x, y = am$y, rho0 = input$rho0_c, alpha = input$alpha_c)
    })

    output$nota_preset_corr <- shiny::renderUI({
      pr <- presets_correlacao()[[input$preset_corr]]
      shiny::req(!is.null(pr))
      shiny::p(class = "small text-muted mb-2", pr$nota)
    })

    output$grafico_corr <- shiny::renderPlot({
      r <- corr_res()
      pr <- presets_correlacao()[[input$preset_corr]]
      p <- paleta_modo(modo())

      if (is.null(r$x)) {
        # Com rho0 = 0 a decisão sai do T exato com t(n - 2); com rho0 != 0, do Z de Fisher
        est <- if (r$usa_t) r$t_stat else r$z_xi
        lim_x <- max(3.6, abs(est) + 1.2)
        zs <- seq(-lim_x, lim_x, length.out = 350L)
        dens <- if (r$usa_t) stats::dt(zs, df = r$gl) else stats::dnorm(zs)
        df_z <- data.frame(z = zs, dens = dens, stringsAsFactors = FALSE)
        df_cauda <- df_z[abs(df_z$z) >= abs(est), , drop = FALSE]
        df_cauda$lado <- sign(df_cauda$z)
        z_crit <- if (r$usa_t) r$t_crit else stats::qnorm(1 - input$alpha_c / 2)
        titulo <- if (r$usa_t) {
          sprintf_p("T = %s (%s = %d) | %s = %s", fmt_num(est, 3), tr("gl", "df"), r$gl, tr("valor-p", "p-value"), fmt_p_app(r$valor_p))
        } else {
          sprintf_p("Z(ξ) = %s | %s = %s", fmt_num(est, 3), tr("valor-p", "p-value"), fmt_p_app(r$valor_p_xi))
        }

        return(
          ggplot2::ggplot(df_z, ggplot2::aes(x = z, y = dens)) +
            ggplot2::geom_area(data = df_cauda, ggplot2::aes(group = lado), fill = p$destaque, alpha = 0.35) +
            ggplot2::geom_line(colour = p$linha, linewidth = 1.0) +
            ggplot2::geom_vline(xintercept = c(-z_crit, z_crit), colour = p$referencia, linetype = "dashed", linewidth = 0.9) +
            ggplot2::geom_vline(xintercept = est, colour = p$destaque, linewidth = 1.15) +
            ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
            ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
            ggplot2::labs(
              title = titulo,
              x = if (r$usa_t) {
                tr("Estatística T = r√(n − 2) / √(1 − r²)", "Statistic T = r√(n − 2) / √(1 − r²)")
              } else {
                tr("Estatística padronizada Z = (ξ − ξ0) / ep", "Standardized statistic Z = (ξ − ξ0) / se")
              },
              y = if (r$usa_t) sprintf_p(tr("Densidade t(%d)", "t(%d) density"), r$gl) else tr("Densidade N(0, 1)", "N(0, 1) density"),
              caption = com_cores(
                tr(
                  "Linha {destaque_f}: estatística observada | Tracejadas {referencia_f_pl}: cortes ±%s",
                  "{Destaque} line: observed statistic | {Referencia} dashed: ±%s cutoffs"
                ),
                modo()
              ) |> sprintf_p(fmt_num(z_crit, 2))
            ) +
            tema_grafico(modo())
        )
      }

      df_xy <- data.frame(x = r$x, y = r$y, stringsAsFactors = FALSE)
      aj <- stats::lm(y ~ x, data = df_xy)
      coefs <- stats::coef(aj)

      ggplot2::ggplot(df_xy, ggplot2::aes(x = x, y = y)) +
        ggplot2::geom_abline(intercept = coefs[1], slope = coefs[2], colour = p$referencia, linetype = "dashed", linewidth = 1.0) +
        ggplot2::geom_point(colour = p$destaque, size = 2.7, alpha = 0.9) +
        ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
        ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
        ggplot2::labs(
          title = if (r$usa_t) {
            sprintf_p("r = %s | T = %s (%s = %d) | %s = %s", fmt_num(r$r, 3), fmt_num(r$t_stat, 2), tr("gl", "df"), r$gl, tr("valor-p", "p-value"), fmt_p_app(r$valor_p))
          } else {
            sprintf_p("r = %s | Z(ξ) = %s | %s = %s", fmt_num(r$r, 3), fmt_num(r$z_xi, 2), tr("valor-p", "p-value"), fmt_p_app(r$valor_p_xi))
          },
          x = pr$rot_x,
          y = pr$rot_y,
          caption = com_cores(
            tr(
              "Pontos {destaque_pl}: amostra (n = %d) | Tracejada {referencia_f}: reta de MQO",
              "{Destaque} points: sample (n = %d) | {Referencia} dashed: OLS line"
            ),
            modo()
          ) |> sprintf_p(r$n)
        ) +
        tema_grafico(modo())
    }, alt = shiny::reactive({
      r <- corr_res()
      sprintf_p(
        tr(
          "Gráfico do teste de correlação linear com n igual a %d: correlação amostral r igual a %s e valor-p igual a %s.",
          "Linear correlation chart with n equal to %d: sample correlation r equals %s and p-value equals %s."
        ),
        r$n, fmt_num(r$r, 3), fmt_p_app(r$valor_p_ativo)
      )
    }))

    output$tabela_corr <- shiny::renderUI({
      r <- corr_res()
      ic_txt <- if (all(is.finite(r$ic_fisher))) fmt_ic(r$ic_fisher[1], r$ic_fisher[2], 3) else "—"
      df <- data.frame(
        Medida = c(
          tr("Correlação amostral r", "Sample correlation r"),
          "T = r√(n − 2) / √(1 − r²) (H₀: ρ = 0)",
          tr("Valor-p exato de T (gl = n − 2)", "Exact T p-value (df = n − 2)"),
          tr("Transformação ξ de Fisher", "Fisher's ξ transform"),
          sprintf_p(tr("Teste Z de Fisher (H₀: ρ = %s)", "Fisher's Z test (H₀: ρ = %s)"), fmt_num(r$rho0, 2)),
          sprintf_p(tr("IC %s para ρ (via ξ)", "%s CI for ρ (via ξ)"), fmt_pct(1 - input$alpha_c, 0))
        ),
        Valor = c(
          fmt_num(r$r, 4),
          sprintf_p("%s (%s = %d)", fmt_num(r$t_stat, 3), tr("gl", "df"), r$gl),
          fmt_p_app(r$valor_p),
          if (is.finite(r$xi)) fmt_num(r$xi, 4) else "—",
          if (is.finite(r$z_xi)) sprintf_p("Z = %s (p = %s)", fmt_num(r$z_xi, 2), fmt_p_app(r$valor_p_xi)) else "—",
          ic_txt
        ),
        stringsAsFactors = FALSE
      )
      names(df) <- c(tr("Quantidade", "Quantity"), tr("Valor", "Value"))
      tabela_html(df, c("", "num"))
    })

    output$leitura_corr <- shiny::renderUI({
      r <- corr_res()
      metodo <- if (r$usa_t) tr("pelo teste t exato (ρ₀ = 0)", "by the exact t test (ρ₀ = 0)") else tr("pela transformação ξ de Fisher (ρ₀ ≠ 0)", "by Fisher's ξ transform (ρ₀ ≠ 0)")
      dec <- if (r$rejeita) tr("Rejeita-se H₀", "H₀ is rejected") else tr("Não se rejeita H₀", "H₀ is not rejected")
      shiny::p(
        class = "small mb-0",
        sprintf_p(
          tr(
            "%s: ρ = %s ao nível %s %s (valor-p = %s).",
            "%s: ρ = %s at the %s level %s (p-value = %s)."
          ),
          dec, fmt_num(r$rho0, 2), fmt_pct(input$alpha_c, 0), metodo, fmt_p_app(r$valor_p_ativo)
        )
      )
    })
  })
}
