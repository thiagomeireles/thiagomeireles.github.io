# =============================================================================
# Script:  mod_parcial_fw.R (Aba 1: Efeitos parciais, Frisch-Waugh e OVB)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-18
#
# Entrada:
#   - _app_scripts/apps/regressao-multipla/modulos/dados.R
# Saída:
#   - UI e server do módulo de efeitos parciais, decomposição de Frisch-Waugh
#     e viés de variável omitida (OVB)
# =============================================================================

mod_parcial_fw_ui <- function(id) {
  ns <- shiny::NS(id)
  pr <- presets_fwl()
  opcoes_pr <- c(
    stats::setNames(names(pr), purrr::map_chr(pr, "rotulo")),
    stats::setNames("personalizado", tr("Personalizado (use os controles)", "Custom (use sliders)"))
  )

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 310,
      shiny::selectInput(
        ns("cenario"),
        tr("Cenário", "Scenario"),
        choices = opcoes_pr,
        selected = "ovb_pos"
      ),
      shiny::sliderInput(
        ns("n"), tr("Tamanho da amostra (n)", "Sample size (n)"),
        min = 30L, max = 300L, value = 120L, step = 10L
      ),
      shiny::sliderInput(
        ns("rho"), tr("Correlação entre X₁ e X₂ (ρ)", "Correlation between X₁ and X₂ (ρ)"),
        min = -0.95, max = 0.95, value = 0.65, step = 0.05
      ),
      shiny::sliderInput(
        ns("beta1"), tr("Efeito parcial verdadeiro de X₁ (β₁)", "True partial effect of X₁ (β₁)"),
        min = -2.5, max = 2.5, value = 1.2, step = 0.1
      ),
      shiny::sliderInput(
        ns("beta2"), tr("Efeito verdadeiro de X₂ (β₂)", "True effect of X₂ (β₂)"),
        min = -2.5, max = 2.5, value = 1.5, step = 0.1
      ),
      shiny::sliderInput(
        ns("sigma"), tr("Ruído do erro (σ)", "Error noise (σ)"),
        min = 0.3, max = 2.5, value = 1.1, step = 0.1
      ),
      shiny::actionButton(ns("sortear"), tr("Nova amostra", "New sample"), class = "btn-outline-primary w-100")
    ),
    bslib::layout_columns(
      col_widths = c(3, 3, 3, 3),
      bslib::value_box(
        title = tr("Curto (β̃₁ sem X₂)", "Short (β̃₁ without X₂)"),
        value = shiny::textOutput(ns("vb_curto")),
        theme = "info"
      ),
      bslib::value_box(
        title = tr("Longo (β̂₁ com X₂)", "Long (β̂₁ with X₂)"),
        value = shiny::textOutput(ns("vb_longo")),
        theme = "primary"
      ),
      bslib::value_box(
        title = tr("OVB na amostra (β̂₂·δ̃₁)", "In-sample OVB (β̂₂·δ̃₁)"),
        value = shiny::textOutput(ns("vb_ovb")),
        theme = "info"
      ),
      bslib::value_box(
        title = tr("Correlação parcial r", "Partial correlation r"),
        value = shiny::textOutput(ns("vb_r_parcial")),
        theme = "primary"
      )
    ),
    bslib::card(
      bslib::card_header(tr("Regressão simples vs. gráfico de regressão parcial (Frisch-Waugh)", "Simple regression vs. partial regression plot (Frisch-Waugh)")),
      bslib::card_body(
        shiny::plotOutput(ns("grafico_fwl"), height = "370px"),
        shiny::p(class = "text-muted small mb-0", shiny::textOutput(ns("nota_cenario")))
      )
    ),
    bslib::card(
      bslib::card_header(tr("Comparação numérica: modelo curto, modelo longo e identidade OVB", "Numerical comparison: short model, long model, and OVB identity")),
      bslib::card_body(shiny::uiOutput(ns("tabela_fwl")))
    ),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(
          shiny::p(tr(
            "Na regressão múltipla Y = β₀ + β₁X₁ + β₂X₂ + u, o coeficiente β̂₁ mede o efeito parcial (ceteris paribus) de X₁ mantendo X₂ fixo (Agresti e Finlay, seção 11.1; Wooldridge, seção 3.2).",
            "In the multiple regression Y = β₀ + β₁X₁ + β₂X₂ + u, β̂₁ measures the partial (ceteris paribus) effect of X₁ holding X₂ fixed (Agresti & Finlay, sec. 11.1; Wooldridge, sec. 3.2)."
          )),
          shiny::p(tr(
            "Pelo teorema de Frisch-Waugh-Lovell, β̂₁ é igual à inclinação da regressão dos resíduos de Y em X₂ contra os resíduos de X₁ em X₂ (Wooldridge, eq. 3.22; Angrist e Pischke, seção 3.1.2, eq. 3.1.3). O painel da direita é o gráfico de regressão parcial de Agresti e Finlay (seção 11.2).",
            "By the Frisch-Waugh-Lovell theorem, β̂₁ equals the slope from regressing residuals of Y on X₂ against residuals of X₁ on X₂ (Wooldridge, eq. 3.22; Angrist & Pischke, sec. 3.1.2, eq. 3.1.3). The right panel is Agresti and Finlay's partial regression plot (sec. 11.2)."
          )),
          shiny::p(tr(
            "Na amostra, as duas regressões se ligam pela identidade β̃₁ = β̂₁ + β̂₂·δ̃₁, em que δ̃₁ é a inclinação de X₂ em X₁ (Wooldridge, eq. 3.23). Em esperança, o viés de omitir X₂ é β₂·δ̃₁: some só se β₂ = 0 ou se X₁ e X₂ forem não correlacionados na amostra (Wooldridge, eqs. 3.45–3.46).",
            "In the sample, the two regressions are tied by the identity β̃₁ = β̂₁ + β̂₂·δ̃₁, where δ̃₁ is the slope of X₂ on X₁ (Wooldridge, eq. 3.23). In expectation, the bias from omitting X₂ is β₂·δ̃₁: it vanishes only if β₂ = 0 or if X₁ and X₂ are uncorrelated in the sample (Wooldridge, eqs. 3.45–3.46)."
          )),
          shiny::p(shiny::strong(tr("Experimente: ", "Try it: ")), tr(
            "alterne entre os cenários de associação espúria, relação mascarada e paradoxo de Simpson para ver quando a regressão simples engana sobre o sinal ou a magnitude de β₁.",
            "switch between spurious association, masked relationship, and Simpson's paradox to see when simple regression misleads on the sign or magnitude of β₁."
          ))
        )
      ),
      cartao_cuidados(
        tr("Cuidados", "Watch out"),
        stats::setNames(
          list(
            tr(
              "Um R² maior ao incluir X₂ não prova causalidade, e R² baixo não invalida uma estimativa ceteris paribus (Wooldridge, seção 3.2).",
              "A higher R² after adding X₂ does not prove causality, and a low R² does not invalidate a ceteris paribus estimate (Wooldridge, sec. 3.2)."
            ),
            tr(
              "Quando β̃₁ some ao controlar X₂, os dados não distinguem causa comum (X₂ → X₁, Y) de mediação (X₁ → X₂ → Y); só a ordem causal decide (Agresti e Finlay, seção 10.3).",
              "When β̃₁ vanishes after controlling for X₂, data alone cannot separate a common cause (X₂ → X₁, Y) from mediation (X₁ → X₂ → Y); causal ordering decides (Agresti & Finlay, sec. 10.3)."
            )
          ),
          c(tr("R² vs. causalidade", "R² vs. causality"), tr("Espúria vs. cadeia", "Spurious vs. chain"))
        )
      )
    )
  )
}

mod_parcial_fw_server <- function(id, modo) {
  shiny::moduleServer(id, function(input, output, session) {
    semente_rv <- shiny::reactiveVal(2026L)

    shiny::observeEvent(input$sortear, {
      semente_rv(semente_rv() + 1L)
    })

    shiny::observeEvent(input$cenario, {
      pr <- presets_fwl()
      if (input$cenario %in% names(pr)) {
        cfg <- pr[[input$cenario]]
        shiny::updateSliderInput(session, "rho", value = cfg$rho)
        shiny::updateSliderInput(session, "beta1", value = cfg$beta1)
        shiny::updateSliderInput(session, "beta2", value = cfg$beta2)
        shiny::updateSliderInput(session, "sigma", value = cfg$sigma)
      }
    }, ignoreInit = TRUE)

    base_z <- shiny::reactive({
      gerar_base_padrao(300L, 3L, semente_rv())
    })

    params_deb <- shiny::reactive({
      list(
        n = input$n,
        rho = input$rho,
        beta1 = input$beta1,
        beta2 = input$beta2,
        sigma = input$sigma
      )
    }) |> shiny::debounce(200)

    res <- shiny::reactive({
      p <- params_deb()
      shiny::req(p$n, p$rho, p$beta1, p$beta2, p$sigma)
      df <- simular_fwl(
        n = p$n, rho = p$rho, beta1 = p$beta1, beta2 = p$beta2,
        sigma = p$sigma, base_z = base_z()
      )
      calcular_fwl_ovb(df)
    })

    output$vb_curto <- shiny::renderText(fmt_num(res()$beta1_til, 3))
    output$vb_longo <- shiny::renderText(fmt_num(res()$beta1_hat, 3))
    output$vb_ovb <- shiny::renderText(fmt_num(res()$vies_ovb, 3))
    output$vb_r_parcial <- shiny::renderText(fmt_num(res()$r_parcial_yx1, 3))

    output$nota_cenario <- shiny::renderText({
      pr <- presets_fwl()
      if (input$cenario %in% names(pr)) {
        cfg <- pr[[input$cenario]]
        igual <- isTRUE(all.equal(input$rho, cfg$rho, tolerance = 1e-6)) &&
          isTRUE(all.equal(input$beta1, cfg$beta1, tolerance = 1e-6)) &&
          isTRUE(all.equal(input$beta2, cfg$beta2, tolerance = 1e-6)) &&
          isTRUE(all.equal(input$sigma, cfg$sigma, tolerance = 1e-6))
        if (igual) {
          return(cfg$nota)
        }
        return(tr(
          "Parâmetros alterados em relação ao cenário selecionado: compare a inclinação bruta (esquerda) com o efeito parcial após remover X₂ (direita).",
          "Parameters modified from the selected scenario: compare the raw slope (left) with the partial effect after removing X₂ (right)."
        ))
      }
      tr(
        "Cenário personalizado: compare a inclinação bruta (esquerda) com o efeito parcial após remover X₂ (direita).",
        "Custom scenario: compare the raw slope (left) with the partial effect after removing X₂ (right)."
      )
    })

    output$grafico_fwl <- shiny::renderPlot(bg = "transparent", {
      r <- res()
      m <- modo()
      pal <- paleta_modo(m)

      df_plot <- rbind(
        data.frame(
          painel = tr('"1. Regressão simples (Y ~ " * X[1] * ")"', '"1. Simple regression (Y ~ " * X[1] * ")"'),
          x = r$df$x1,
          y = r$df$y,
          stringsAsFactors = FALSE
        ),
        data.frame(
          painel = tr('"2. Parcial Frisch-Waugh (res. Y ~ res. " * X[1] * ")"', '"2. Partial Frisch-Waugh (res. Y ~ res. " * X[1] * ")"'),
          x = r$df$r_x1,
          y = r$df$r_y,
          stringsAsFactors = FALSE
        )
      )
      df_plot$painel <- factor(df_plot$painel, levels = unique(df_plot$painel))

      sub <- sprintf(
        tr("Simples = %s  |  Parcial (FWL) = %s  |  OVB na amostra = %s",
           "Simple = %s  |  Partial (FWL) = %s  |  In-sample OVB = %s"),
        fmt_num(r$beta1_til, 3), fmt_num(r$beta1_hat, 3), fmt_num(r$vies_ovb, 3)
      )

      ggplot2::ggplot(df_plot, ggplot2::aes(x = x, y = y)) +
        ggplot2::geom_point(colour = pal$destaque, alpha = 0.72, size = 2.1) +
        ggplot2::geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = pal$referencia, linewidth = 1.1) +
        # Rótulos dos painéis em plotmath: a fonte do Space não tem subscritos Unicode
        ggplot2::facet_wrap(~ painel, scales = "free", labeller = ggplot2::label_parsed) +
        ggplot2::labs(
          title = tr(
            quote(bold("Omissão de " * X[2] * " vs. remoção linear de " * X[2])),
            quote(bold("Omitting " * X[2] * " vs. partialling out " * X[2]))
          ),
          subtitle = sub,
          x = tr(quote(X[1] ~ "(esq.) ou resíduo de" ~ X[1] ~ "(dir.)"), quote(X[1] ~ "(left) or" ~ X[1] ~ "residual (right)")),
          y = tr("Y (esq.) ou resíduo de Y (dir.)", "Y (left) or Y residual (right)"),
          caption = com_cores(tr("Pontos {destaque_f_pl}; reta de MQO {referencia_f}", "{Destaque} points; {referencia} OLS line"), m)
        ) +
        tema_grafico(m) +
        # theme_minimal fixa strip.text em cinza-escuro, que some no modo escuro
        ggplot2::theme(strip.text = ggplot2::element_text(colour = pal$texto, size = 13))
    }, alt = tr(
      "Dois diagramas de dispersão lado a lado comparando a regressão simples de Y em X₁ com o gráfico de regressão parcial de Frisch-Waugh após remover X₂.",
      "Two side-by-side scatterplots comparing the simple regression of Y on X₁ with the Frisch-Waugh partial regression plot after partialling out X₂."
    ))

    output$tabela_fwl <- shiny::renderUI({
      r <- res()
      df_tab <- data.frame(
        Medida = c(
          tr("Inclinação curta β̃₁ (Y ~ X₁)", "Short slope β̃₁ (Y ~ X₁)"),
          tr("Inclinação longa β̂₁ (Y ~ X₁ + X₂)", "Long slope β̂₁ (Y ~ X₁ + X₂)"),
          tr("Inclinação Frisch-Waugh (r_Y ~ r_X₁)", "Frisch-Waugh slope (r_Y ~ r_X₁)"),
          tr("Efeito de X₂ (β̂₂) × relação auxiliar (δ̃₁)", "Effect of X₂ (β̂₂) × auxiliary slope (δ̃₁)"),
          tr("Identidade OVB (β̂₁ + β̂₂·δ̃₁)", "OVB identity (β̂₁ + β̂₂·δ̃₁)"),
          tr("Coeficientes padronizados (b₁*, b₂*)", "Standardized coefficients (b₁*, b₂*)"),
          tr("R² curto / R² longo / R² ajustado", "Short R² / Long R² / Adjusted R²")
        ),
        Valor = c(
          sprintf("%s (EP = %s)", fmt_num(r$beta1_til, 4), fmt_num(r$ep_beta1_til, 4)),
          sprintf("%s (EP = %s)", fmt_num(r$beta1_hat, 4), fmt_num(r$ep_beta1_hat, 4)),
          fmt_num(r$beta1_fwl, 4),
          sprintf("%s × %s = %s", fmt_num(r$beta2_hat, 3), fmt_num(r$delta_til, 3), fmt_num(r$vies_ovb, 4)),
          fmt_num(r$beta1_hat + r$vies_ovb, 4),
          sprintf("b₁* = %s | b₂* = %s", fmt_num(r$b1_pad, 3), fmt_num(r$b2_pad, 3)),
          sprintf("%s / %s / %s", fmt_num(r$r2_curto, 3), fmt_num(r$r2_longo, 3), fmt_num(r$r2_adj_longo, 3))
        ),
        stringsAsFactors = FALSE
      )
      names(df_tab) <- c(tr("Quantidade", "Quantity"), tr("Estimativa", "Estimate"))
      tabela_html(df_tab, c("", "num"))
    })
  })
}
