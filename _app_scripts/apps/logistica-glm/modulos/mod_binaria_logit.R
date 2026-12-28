# =============================================================================
# Script:  mod_binaria_logit.R (Aba 1: Resposta binária — LPM, Logit e Probit)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-28
#
# Entrada:
#   - _app_scripts/apps/logistica-glm/modulos/dados.R
# Saída:
#   - UI e server da comparação LPM (HC1) vs. Logit vs. Probit, tangente local,
#     razão de chances, regra β/4, PEA e APE
# =============================================================================

mod_binaria_logit_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 315,
      shiny::selectInput(
        ns("fonte"),
        tr("Conjunto de dados", "Dataset"),
        choices = stats::setNames(
          c("cartao", "challenger", "sim"),
          c(
            tr("Cartão de crédito (A&F, Tab. 15.1)", "Credit card (A&F, Table 15.1)"),
            tr("Challenger O-ring (C&B, Tab. 12.3.1)", "Challenger O-ring (C&B, Table 12.3.1)"),
            tr("Simulação logística", "Logistic simulation")
          )
        ),
        selected = "cartao"
      ),
      shiny::radioButtons(
        ns("escala"),
        tr("Escala do gráfico", "Plot scale"),
        choices = stats::setNames(
          c("prob", "logit"),
          c(
            tr("Probabilidade P(Y = 1 | X)", "Probability P(Y = 1 | X)"),
            tr("Escala linear (logit / probit)", "Linear scale (logit / probit)")
          )
        ),
        selected = "prob"
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == 'sim'", ns("fonte")),
        shiny::sliderInput(ns("n_sim"), tr("Tamanho da amostra (n)", "Sample size (n)"),
                           min = 50L, max = 500L, value = 250L, step = 25L),
        shiny::sliderInput(ns("alpha_sim"), tr("Intercepto verdadeiro (α)", "True intercept (α)"),
                           min = -2.5, max = 2.5, value = -0.5, step = 0.1),
        shiny::sliderInput(ns("beta_sim"), tr("Inclinação verdadeira (β)", "True slope (β)"),
                           min = -3.0, max = 3.0, value = 1.8, step = 0.1),
        shiny::actionButton(ns("sortear"), tr("Nova amostra", "New sample"), class = "btn-outline-primary w-100 mb-2")
      ),
      shiny::sliderInput(ns("x0"), tr("Ponto de avaliação (x₀)", "Evaluation point (x₀)"),
                         min = 12, max = 65, value = 25, step = 0.2),
      shiny::sliderInput(ns("dx"), tr("Incremento (Δx)", "Increment (Δx)"),
                         min = 1, max = 15, value = 1, step = 1),
      shiny::checkboxInput(ns("mostrar_tangente"), tr("Mostrar tangente local do Logit em x₀", "Show local Logit tangent at x₀"), value = TRUE)
    ),
    bslib::layout_columns(
      col_widths = c(3, 3, 3, 3),
      bslib::value_box(
        title = tr("Razão de chances (e^β̂)", "Odds ratio (e^β̂)"),
        value = shiny::textOutput(ns("vb_or")),
        theme = "primary"
      ),
      bslib::value_box(
        title = tr("Ponto de 50% (x₅₀ = −α̂/β̂)", "50% point (x₅₀ = −α̂/β̂)"),
        value = shiny::textOutput(ns("vb_x50")),
        theme = "info"
      ),
      bslib::value_box(
        title = tr("β̂ Logit / β̂ Probit (≈ 1,6)", "β̂ Logit / β̂ Probit (≈ 1.6)"),
        value = shiny::textOutput(ns("vb_razao")),
        theme = "primary"
      ),
      bslib::value_box(
        title = tr("Previsões LPM fora de [0, 1]", "LPM predictions outside [0, 1]"),
        value = shiny::textOutput(ns("vb_fora")),
        theme = "info"
      )
    ),
    bslib::card(
      bslib::card_header(tr("LPM, Logit e Probit: probabilidade em S versus preditor linear", "LPM, Logit and Probit: S-curve probability versus linear predictor")),
      bslib::card_body(
        shiny::plotOutput(ns("grafico_bin"), height = "380px"),
        shiny::p(class = "text-muted small mb-0", shiny::textOutput(ns("nota_bin")))
      )
    ),
    bslib::card(
      bslib::card_header(tr("Comparação de escalas, efeito em x₀, PEA e APE", "Scale comparison, effect at x₀, PEA and APE")),
      bslib::card_body(shiny::uiOutput(ns("tabela_bin")))
    ),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(
          shiny::p(tr(
            "Quando o desfecho Y é binário (0 ou 1), a média condicional coincide com a probabilidade de ocorrência P(Y = 1 | X). Wooldridge (2013, seções 7.5 e 8.5) e Angrist e Pischke (2009, seção 3.4.2) mostram que o modelo de probabilidade linear (LPM) estima P(Y = 1 | X) = α + βX diretamente por mínimos quadrados, mas produz previsões fora de [0, 1] nos extremos de X e impõe variância heterocedástica p(X)[1 − p(X)], razão pela qual se adotam erros-padrão robustos HC₁ (White, 1980).",
            "When the outcome Y is binary (0 or 1), its conditional mean equals the response probability P(Y = 1 | X). Wooldridge (2013, secs. 7.5 and 8.5) and Angrist and Pischke (2009, sec. 3.4.2) show that the linear probability model (LPM) estimates P(Y = 1 | X) = α + βX directly by least squares, yet it predicts outside [0, 1] in the tails of X and induces heteroscedastic variance p(X)[1 − p(X)], which is why HC₁ robust standard errors are used (White, 1980)."
          )),
          shiny::p(tr(
            "Para manter as previsões estritamente em (0, 1), Agresti e Finlay (2009, seções 8.4 e 15.1) e Casella e Berger (2002, seção 12.3.1) aplicam a ligação canônica logit log[P/(1 − P)] = α + βX, enquanto o modelo Probit adota a inversa normal Φ⁻¹(P) = α + βX, ambos estimados por máxima verossimilhança (Wooldridge, 2013, seção 17.1). Nesses modelos, o impacto de X sobre a probabilidade deixa de ser constante: a inclinação da reta tangente em x₀ vale β̂P̂(1 − P̂) e atinge o teto β̂/4 exatamente em P̂ = 0,50 (onde x₅₀ = −α̂/β̂).",
            "To keep predictions strictly inside (0, 1), Agresti and Finlay (2009, secs. 8.4 and 15.1) and Casella and Berger (2002, sec. 12.3.1) apply the canonical logit link log[P/(1 − P)] = α + βX, whereas Probit uses the normal inverse Φ⁻¹(P) = α + βX, both fitted by maximum likelihood (Wooldridge, 2013, sec. 17.1). Under either curve, the effect of X on probability is no longer constant: the tangent slope at x₀ equals β̂P̂(1 − P̂) and peaks at β̂/4 where P̂ = 0.50 (at x₅₀ = −α̂/β̂)."
          )),
          shiny::p(tr(
            "Uma vez que os coeficientes brutos operam em escalas distintas (em geral β̂_logit ≈ 1,6·β̂_probit e β̂_LPM ≈ β̂_logit/4), Wooldridge (2013, eqs. 17.14–17.15) recomenda comparar as três especificações pelo efeito parcial na média (PEA) ou, preferencialmente, pelo efeito parcial médio na amostra (APE), avaliando o ajuste pelo pseudo-R² de McFadden (1974). Na escala das chances, e^β̂ multiplica as chances (odds) a cada unidade adicional de X, ainda que nos exemplos observacionais essa associação condicional não estabeleça efeito causal.",
            "Since raw coefficients live on different scales (typically β̂_logit ≈ 1.6·β̂_probit and β̂_LPM ≈ β̂_logit/4), Wooldridge (2013, eqs. 17.14–17.15) recommends comparing specifications through the partial effect at the average (PEA) or, preferably, the average partial effect across the sample (APE), alongside McFadden's (1974) pseudo-R². On the odds scale, e^β̂ multiplies the odds per unit increase in X, although in observational data this conditional association does not establish a causal effect."
          )),
          shiny::p(shiny::strong(tr("Experimente: ", "Try it: ")), tr(
            "no conjunto do cartão de crédito, mova x₀ de 15 para 33,4 mil euros (onde P̂ ≈ 0,50) e depois para 60 mil euros; compare a inclinação local da tangente com o teto β̂/4 = 0,0264. Em seguida, troque para Challenger e deslize x₀ até 31 °F para inspecionar a extrapolação fora do intervalo observado.",
            "in the credit card dataset, move x₀ from 15 to 33.4 thousand euros (where P̂ ≈ 0.50) and then to 60 thousand euros; compare the local tangent slope against the β̂/4 = 0.0264 ceiling. Next, switch to Challenger and slide x₀ down to 31 °F to inspect extrapolation far below observed launches."
          ))
        )
      ),
      cartao_cuidados(
        tr("Cuidados", "Watch out"),
        stats::setNames(
          list(
            tr(
              "McElreath (2020, seção 11.1.2) alerta que e^β̂ mede uma razão de chances (odds ratio), e não um risco relativo: quando a probabilidade basal já é alta, dobrar as chances desloca a probabilidade em poucos pontos percentuais.",
              "McElreath (2020, sec. 11.1.2) warns that e^β̂ is an odds ratio rather than a risk ratio: when baseline probability is already high, doubling the odds shifts probability by very few percentage points."
            ),
            tr(
              "Em pesquisas amostrais complexas, com estratos, conglomerados e pesos, Lohr (1999, seção 11.5) lembra que o desenho afeta os erros-padrão da logística tanto quanto os da regressão linear, de modo que os EPs de glm(), que supõem observações independentes, deixam de valer; Lu e Lohr (2021, cap. 11) estimam o modelo com survey::svyglm(..., family = quasibinomial()), fora do escopo deste app. Em desenhos caso-controle, Prentice e Pyke (1979), citados por Lohr (1999, seção 11.5), mostram que a seleção em Y altera só o intercepto e preserva as inclinações logísticas.",
              "In complex surveys with strata, clusters and weights, Lohr (1999, sec. 11.5) notes that the design affects logistic standard errors just as it affects linear regression ones, so glm() standard errors, which assume independent observations, no longer hold; Lu and Lohr (2021, ch. 11) fit the model with survey::svyglm(..., family = quasibinomial()), outside this app's scope. In case-control designs, Prentice and Pyke (1979), cited by Lohr (1999, sec. 11.5), show that outcome-dependent sampling changes only the intercept and preserves the logistic slopes."
            )
          ),
          c(
            tr("Chances vs. probabilidade", "Odds vs. probability"),
            tr("Amostras complexas e caso-controle", "Complex surveys & case-control")
          )
        )
      )
    )
  )
}

mod_binaria_logit_server <- function(id, modo) {
  shiny::moduleServer(id, function(input, output, session) {
    semente_rv <- shiny::reactiveVal(2026L)

    shiny::observeEvent(input$sortear, {
      semente_rv(semente_rv() + 1L)
    })

    base_sim <- shiny::reactive({
      gerar_base_binaria(n_max = 500L, semente = semente_rv())
    })

    # Atualiza limites de x₀ e Δx ao trocar de conjunto de dados (sem freezeReactiveValue para evitar bloqueio quando dx = 1 se mantém)
    shiny::observeEvent(input$fonte, {
      if (identical(input$fonte, "cartao")) {
        shiny::updateSliderInput(session, "x0", min = 12, max = 65, value = 25, step = 0.2)
        shiny::updateSliderInput(session, "dx", min = 1, max = 15, value = 1, step = 1)
      } else if (identical(input$fonte, "challenger")) {
        shiny::updateSliderInput(session, "x0", min = 31, max = 81, value = 65, step = 1)
        shiny::updateSliderInput(session, "dx", min = 1, max = 10, value = 1, step = 1)
      } else {
        shiny::updateSliderInput(session, "x0", min = -3, max = 3, value = 0, step = 0.2)
        shiny::updateSliderInput(session, "dx", min = 0.2, max = 2, value = 1, step = 0.2)
      }
    }, ignoreInit = TRUE)

    params_deb <- shiny::reactive({
      list(
        fonte = input$fonte,
        n_sim = input$n_sim,
        alpha_sim = input$alpha_sim,
        beta_sim = input$beta_sim,
        x0 = input$x0,
        dx = input$dx
      )
    }) |> shiny::debounce(200)

    ajuste <- shiny::reactive({
      p <- params_deb()
      shiny::req(p$fonte, is.finite(p$x0), is.finite(p$dx))
      df <- if (identical(p$fonte, "cartao")) {
        dados_cartao_af()
      } else if (identical(p$fonte, "challenger")) {
        dados_challenger_cb()
      } else {
        shiny::req(is.finite(p$n_sim), is.finite(p$alpha_sim), is.finite(p$beta_sim))
        simular_binaria(n = p$n_sim, alpha = p$alpha_sim, beta = p$beta_sim, base = base_sim())
      }
      # Garante x0 e dx dentro da faixa do dataset mesmo em transições rápidas
      rx <- range(df$x)
      x0_uso <- if (identical(p$fonte, "challenger")) min(max(p$x0, 31), 85) else min(max(p$x0, rx[1] - 5), rx[2] + 5)
      dx_uso <- min(max(p$dx, 0.2), 15)
      ajustar_binaria_comp(df, x0 = x0_uso, dx = dx_uso)
    })

    output$vb_or <- shiny::renderText({
      r <- ajuste()
      if (!is.finite(r$or_1)) return("—")
      fmt_num(r$or_1, 3)
    })

    output$vb_x50 <- shiny::renderText({
      r <- ajuste()
      if (!is.finite(r$x50_logit)) return("—")
      fmt_num(r$x50_logit, 2)
    })

    output$vb_razao <- shiny::renderText({
      r <- ajuste()
      if (!is.finite(r$razao_logit_probit)) return("—")
      fmt_num(r$razao_logit_probit, 2)
    })

    output$vb_fora <- shiny::renderText({
      r <- ajuste()
      paste0(r$n_fora_lpm, " / ", r$n)
    })

    output$grafico_bin <- shiny::renderPlot({
      r <- ajuste()
      m <- modo()
      pal <- paleta_modo(m)
      g <- r$grade
      df_obs <- r$df
      df_obs$prop <- df_obs$s / df_obs$n

      rot_x <- if (identical(input$fonte, "cartao")) {
        tr("Renda anual (milhares de euros)", "Annual income (thousand euros)")
      } else if (identical(input$fonte, "challenger")) {
        tr("Temperatura no lançamento (°F)", "Launch temperature (°F)")
      } else {
        tr("Preditor X", "Predictor X")
      }

      if (identical(input$escala, "logit")) {
        niveis_lin <- c(tr("Logit (log-odds)", "Logit (log-odds)"), tr("Probit (z)", "Probit (z)"))
        df_lin <- rbind(
          data.frame(x = g$x, y = g$eta_logit, modelo = niveis_lin[1]),
          data.frame(x = g$x, y = g$eta_probit, modelo = niveis_lin[2])
        )
        df_lin$modelo <- factor(df_lin$modelo, levels = niveis_lin)
        cores <- stats::setNames(c(pal$destaque, pal$referencia), niveis_lin)
        return(
          ggplot2::ggplot(df_lin, ggplot2::aes(x = x, y = y, colour = modelo, linetype = modelo)) +
            ggplot2::geom_hline(yintercept = 0, colour = pal$neutro, linetype = "dotted", linewidth = 0.7) +
            ggplot2::geom_line(linewidth = 1.15) +
            ggplot2::scale_colour_manual(values = cores) +
            ggplot2::scale_linetype_manual(values = stats::setNames(c("solid", "dashed"), niveis_lin)) +
            ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
            ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
            ggplot2::labs(
              title = tr("Preditor linear nas escalas logit e probit", "Linear predictor on logit and probit scales"),
              subtitle = com_cores(tr(
                "No link, as duas relações são retas; a inclinação do Logit é cerca de 1,6× a do Probit",
                "On the link scale, both relations are linear; Logit's slope is about 1.6× Probit's"
              ), m),
              x = rot_x,
              y = expression(eta),
              colour = NULL, linetype = NULL,
              caption = tr("Fonte: cálculos do app | Paleta viridis", "Source: app calculations | Viridis palette")
            ) +
            tema_grafico(m) +
            ggplot2::theme(legend.position = "bottom")
        )
      }

      # Escala de probabilidade
      df_curvas <- rbind(
        data.frame(x = g$x, y = g$p_logit, modelo = "Logit"),
        data.frame(x = g$x, y = g$p_probit, modelo = "Probit"),
        data.frame(x = g$x, y = g$p_lpm, modelo = "LPM")
      )
      df_curvas$modelo <- factor(df_curvas$modelo, levels = c("Logit", "Probit", "LPM"))
      cores_m <- c(Logit = pal$destaque, Probit = pal$referencia, LPM = pal$apoio)
      lt_m <- c(Logit = "solid", Probit = "dashed", LPM = "dotdash")

      p <- ggplot2::ggplot() +
        ggplot2::geom_hline(yintercept = c(0, 1), colour = pal$neutro, linetype = "dotted", linewidth = 0.7) +
        ggplot2::geom_line(
          data = df_curvas,
          ggplot2::aes(x = x, y = y, colour = modelo, linetype = modelo),
          linewidth = 1.1
        ) +
        ggplot2::geom_point(
          data = df_obs,
          ggplot2::aes(x = x, y = prop, size = n),
          colour = pal$texto, alpha = 0.72
        ) +
        ggplot2::scale_colour_manual(values = cores_m) +
        ggplot2::scale_linetype_manual(values = lt_m) +
        ggplot2::scale_size_continuous(range = c(2.0, 5.5), guide = "none") +
        ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
        ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
        ggplot2::coord_cartesian(ylim = c(-0.22, 1.22))

      if (isTRUE(input$mostrar_tangente)) {
        dx_tan <- 0.14 * diff(range(g$x))
        x_tan <- c(r$x0 - dx_tan, r$x0 + dx_tan)
        y_tan <- r$p_x0_logit + r$incl_local_x0 * (x_tan - r$x0)
        df_tan <- data.frame(x = x_tan, y = y_tan)
        df_pt <- data.frame(x = r$x0, y = r$p_x0_logit)
        p <- p +
          ggplot2::geom_line(data = df_tan, ggplot2::aes(x = x, y = y),
                             colour = pal$linha, linewidth = 0.9, linetype = "solid") +
          ggplot2::geom_point(data = df_pt, ggplot2::aes(x = x, y = y),
                              colour = pal$linha, fill = pal$destaque, shape = 21, size = 3.8, stroke = 1.1)
      }

      sub_txt <- sprintf_p(
        tr(
          "Em x0 = %s: P(x0) = %s, tangente = %s por unidade (regra b/4 = %s)",
          "At x0 = %s: P(x0) = %s, tangent = %s per unit (b/4 rule = %s)"
        ),
        fmt_num(r$x0, 1), fmt_prob_glm(r$p_x0_logit, 3),
        fmt_num(r$incl_local_x0, 4), fmt_num(r$regra_b4, 4)
      )

      p +
        ggplot2::labs(
          title = tr("Curvas ajustadas: Logit, Probit e LPM", "Fitted curves: Logit, Probit and LPM"),
          subtitle = sub_txt,
          x = rot_x,
          y = tr("Probabilidade P(Y = 1 | X)", "Probability P(Y = 1 | X)"),
          colour = NULL, linetype = NULL,
          caption = tr("Pontos proporcionais a n | Linhas pontilhadas marcam 0 e 1", "Points sized by n | Dotted lines mark 0 and 1")
        ) +
        tema_grafico(m) +
        ggplot2::theme(legend.position = "bottom")
    }, alt = function() {
      r <- ajuste()
      if (identical(input$escala, "logit")) {
        tr("Retas ajustadas nas escalas logit e probit.", "Fitted lines on the logit and probit scales.")
      } else {
        sprintf(
          tr("Gráfico comparando curvas em S de Logit e Probit com a reta LPM; em x₀ = %s a inclinação local do Logit é %s.",
             "Plot comparing Logit and Probit S-curves with the LPM line; at x₀ = %s the local Logit slope is %s."),
          fmt_num(r$x0, 1), fmt_num(r$incl_local_x0, 4)
        )
      }
    })

    output$nota_bin <- shiny::renderText({
      r <- ajuste()
      base_nota <- sprintf(
        tr(
          "Mudando X de %s para %s (Δx = %s): P̂ no Logit vai de %s para %s (variação exata: %s p.p.); as chances são multiplicadas por %s.",
          "Moving X from %s to %s (Δx = %s): Logit P̂ goes from %s to %s (exact change: %s pp); odds are multiplied by %s."
        ),
        fmt_num(r$x0, 1), fmt_num(r$x0 + r$dx, 1), fmt_num(r$dx, 1),
        fmt_prob_glm(r$p_x0_logit, 3), fmt_prob_glm(r$p_x0_dx_logit, 3),
        fmt_num(100 * r$delta_p_exato, 1), fmt_num(r$or_dx, 3)
      )
      if (identical(input$fonte, "cartao")) {
        return(paste0(
          base_nota, " ",
          tr("(Agresti e Finlay, Ex. 15.1: x₅₀ = 33,4 mil euros exato; o livro imprime 33,5 usando −3,518/0,105 arredondados.)",
             "(Agresti & Finlay, Ex. 15.1: exact x₅₀ = 33.4 thousand euros; the book prints 33.5 from rounded −3.518/0.105.)")
        ))
      }
      if (identical(input$fonte, "challenger")) {
        p31 <- stats::plogis(r$b_logit[[1]] + r$b_logit[[2]] * 31)
        return(paste0(
          base_nota, " ",
          sprintf(
            tr("Extrapolação do Challenger em 31 °F: P̂(falha) = %s (Casella e Berger, Ex. 12.3.1: 0,9996; Dalal et al., 1989).",
               "Challenger extrapolation at 31 °F: P̂(failure) = %s (Casella & Berger, Ex. 12.3.1: 0.9996; Dalal et al., 1989)."),
            fmt_prob_glm(p31, 4)
          )
        ))
      }
      base_nota
    })

    output$tabela_bin <- shiny::renderUI({
      r <- ajuste()
      df_tab <- data.frame(
        Modelo = c(tr("LPM (MQO + EP HC₁)", "LPM (OLS + HC₁ SE)"), "Logit", "Probit"),
        alpha = c(fmt_num(r$b_lpm[[1]], 4), fmt_num(r$b_logit[[1]], 4), fmt_num(r$b_probit[[1]], 4)),
        beta = c(fmt_num(r$b_lpm[[2]], 4), fmt_num(r$b_logit[[2]], 4), fmt_num(r$b_probit[[2]], 4)),
        ep = c(fmt_num(r$se_lpm_hc1[[2]], 4), fmt_num(r$se_logit[[2]], 4), fmt_num(r$se_probit[[2]], 4)),
        pea = c(fmt_num(r$b_lpm[[2]], 4), fmt_num(r$pea_logit, 4), fmt_num(r$pea_probit, 4)),
        ape = c(fmt_num(r$b_lpm[[2]], 4), fmt_num(r$ape_logit, 4), fmt_num(r$ape_probit, 4)),
        ajuste = c(
          paste0("R² = ", fmt_num(summary(r$mod_lpm)$r.squared, 3)),
          paste0("McFadden = ", fmt_num(r$mcfadden_logit, 3)),
          paste0("McFadden = ", fmt_num(r$mcfadden_probit, 3))
        ),
        stringsAsFactors = FALSE
      )
      names(df_tab) <- c(
        tr("Modelo", "Model"),
        "α̂",
        "β̂",
        tr("EP(β̂)", "SE(β̂)"),
        "PEA",
        "APE",
        tr("Ajuste", "Fit")
      )
      shiny::tagList(
        tabela_html(df_tab, c("", "num", "num", "num", "num", "num", "leitura")),
        shiny::p(
          class = "text-muted small mt-2 mb-0",
          sprintf(
            tr(
              "IC 95%% de Wald para a razão de chances e^β̂ (Logit, +1 unidade): %s. No LPM, EP convencional de β̂ = %s vs. robusto HC₁ = %s.",
              "95%% Wald CI for the odds ratio e^β̂ (Logit, +1 unit): %s. In LPM, conventional SE of β̂ = %s vs. HC₁ robust = %s."
            ),
            fmt_ic(r$or_1_ic[1], r$or_1_ic[2], 3),
            fmt_num(r$se_lpm_conv[[2]], 4),
            fmt_num(r$se_lpm_hc1[[2]], 4)
          )
        )
      )
    })
  })
}
