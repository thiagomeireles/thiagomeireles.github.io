# =============================================================================
# Script:  mod_alem_glm.R (Para ir além: Família exponencial, IRLS e separação)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-18
#
# Entrada:
#   - _app_scripts/apps/logistica-glm/modulos/dados.R
# Saída:
#   - UI e server cobrindo: (1) família exponencial, ligações logit/probit/
#     cloglog e simulação preditiva a priori; (2) Newton-Raphson / IRLS passo
#     a passo sobre contornos da log-verossimilhança; e (3) separação completa,
#     efeito Hauck-Donner e regularização Cauchy(0, 2.5) (Gelman eqs. 16.7–16.11)
# =============================================================================

mod_alem_glm_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 315,
      shiny::radioButtons(
        ns("topico"),
        tr("Tópico avançado", "Advanced topic"),
        choices = stats::setNames(
          c("ligacoes_prior", "irls", "separacao"),
          c(
            tr("Ligações e simulação a priori", "Links & prior predictive"),
            tr("Newton-Raphson / IRLS passo a passo", "Step-by-step Newton-Raphson / IRLS"),
            tr("Separação, Hauck-Donner e Cauchy", "Separation, Hauck-Donner & Cauchy")
          )
        ),
        selected = "separacao"
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == 'ligacoes_prior'", ns("topico")),
        shiny::radioButtons(
          ns("fam_prior"),
          tr("Visualização", "View"),
          choices = stats::setNames(
            c("logit", "poisson", "links"),
            c(
              tr("Priori preditiva: Logit", "Prior predictive: Logit"),
              tr("Priori preditiva: Poisson", "Prior predictive: Poisson"),
              tr("Comparar ligações (logit, probit, cloglog)", "Compare links (logit, probit, cloglog)")
            )
          ),
          selected = "logit"
        ),
        shiny::conditionalPanel(
          condition = sprintf("input['%s'] != 'links'", ns("fam_prior")),
          shiny::sliderInput(ns("sigma_a"), tr("Desvio-padrão da priori em α (σ_α)", "Prior SD on α (σ_α)"),
                             min = 0.2, max = 10.0, value = 1.5, step = 0.1)
        )
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == 'irls'", ns("topico")),
        shiny::sliderInput(ns("iter_t"), tr("Iteração do IRLS (t)", "IRLS iteration (t)"),
                           min = 0L, max = 8L, value = 4L, step = 1L),
        shiny::sliderInput(ns("a0_irls"), tr("Chute inicial α⁽⁰⁾", "Initial guess α⁽⁰⁾"),
                           min = -4, max = 4, value = 0, step = 0.5),
        shiny::sliderInput(ns("b0_irls"), tr("Chute inicial β⁽⁰⁾", "Initial guess β⁽⁰⁾"),
                           min = -0.3, max = 0.3, value = 0, step = 0.05)
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == 'separacao'", ns("topico")),
        shiny::sliderInput(
          ns("n_suc_black"),
          tr("Votos republicanos no grupo (0 = separação completa)", "Republican votes in group (0 = complete separation)"),
          min = 0L, max = 6L, value = 0L, step = 1L
        ),
        shiny::sliderInput(
          ns("escala_cauchy"),
          tr("Escala da priori Cauchy (s)", "Cauchy prior scale (s)"),
          min = 1.0, max = 5.0, value = 2.5, step = 0.5
        )
      )
    ),
    bslib::layout_columns(
      col_widths = c(4, 4, 4),
      bslib::value_box(title = shiny::textOutput(ns("vb1_t")), value = shiny::textOutput(ns("vb1_v")), theme = "primary"),
      bslib::value_box(title = shiny::textOutput(ns("vb2_t")), value = shiny::textOutput(ns("vb2_v")), theme = "info"),
      bslib::value_box(title = shiny::textOutput(ns("vb3_t")), value = shiny::textOutput(ns("vb3_v")), theme = "primary")
    ),
    bslib::card(
      bslib::card_header(shiny::textOutput(ns("tit_graf_alem"))),
      bslib::card_body(
        shiny::plotOutput(ns("grafico_alem"), height = "380px"),
        shiny::p(class = "text-muted small mb-0", shiny::textOutput(ns("nota_alem")))
      )
    ),
    bslib::card(
      bslib::card_header(shiny::textOutput(ns("tit_tab_alem"))),
      bslib::card_body(shiny::uiOutput(ns("tabela_alem")))
    ),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(
          shiny::p(tr(
            "Todo GLM combina três peças (Nelder e Wedderburn, 1972; Casella e Berger, seção 12.3.1; Gelman et al., seção 16.1): componente aleatório da família exponencial, preditor linear η = Xβ e função de ligação g(μ) = η. Além de logit e probit, a ligação log-log complementar (cloglog) é assimétrica.",
            "Every GLM combines three pieces (Nelder & Wedderburn, 1972; Casella & Berger, sec. 12.3.1; Gelman et al., sec. 16.1): an exponential-family random component, a linear predictor η = Xβ, and a link function g(μ) = η. Beyond logit and probit, the complementary log-log (cloglog) link is asymmetric."
          )),
          shiny::p(tr(
            "Na logística, a log-verossimilhança é estritamente côncava, e o algoritmo Newton-Raphson equivale a mínimos quadrados iterativamente reponderados (IRLS) com pesos wᵢ = nᵢpᵢ(1 − pᵢ) (Casella e Berger, seção 12.6.4; Yuksel e Aydede, seção 32.3). Pontos perto de p = 0,5 puxam mais o ajuste que extremos perto de 0 ou 1.",
            "In logistic regression, the log-likelihood is strictly concave, and Newton-Raphson equals iteratively reweighted least squares (IRLS) with weights wᵢ = nᵢpᵢ(1 − pᵢ) (Casella & Berger, sec. 12.6.4; Yuksel & Aydede, sec. 32.3). Points near p = 0.5 carry more weight than extremes near 0 or 1."
          )),
          shiny::p(tr(
            "Sob separação completa (como na pesquisa de 1964 em Gelman et al., seção 16.3, Tabela 16.1), o EMV vai para ±∞ e dispara o efeito Hauck-Donner: o erro-padrão explode mais rápido que β̂, fazendo a estatística de Wald cair para perto de zero enquanto o LRT continua rejeitando H₀ (Hauck e Donner, 1977). Padronizar entradas (DP = 0,5) e aplicar Cauchy(0, 2,5) estabiliza a estimativa sem apagar o preditor (Gelman et al., 2008).",
            "Under complete separation (as in the 1964 poll in Gelman et al., sec. 16.3, Table 16.1), the MLE diverges to ±∞ and triggers the Hauck-Donner effect: the standard error blows up faster than β̂, shrinking the Wald statistic toward zero while the LRT still rejects H₀ (Hauck & Donner, 1977). Standardizing inputs (SD = 0.5) and applying Cauchy(0, 2.5) stabilizes the estimate without dropping the predictor (Gelman et al., 2008)."
          )),
          shiny::p(shiny::strong(tr("Experimente: ", "Try it: ")), tr(
            "com 0 votos republicanos no grupo (separação completa), compare Wald e LRT na tabela abaixo; depois suba para 3 votos para ver a concavidade interior voltar. No tópico de simulações a priori, eleve σ_α para 10 no logit e observe a massa empilhada em 0 e 1.",
            "with 0 Republican votes in the group (complete separation), compare Wald and LRT in the table below; then raise it to 3 votes to restore an interior maximum. In prior predictive simulation, push σ_α to 10 in logit and watch mass pile up at 0 and 1."
          ))
        )
      ),
      cartao_cuidados(
        tr("Cuidados", "Watch out"),
        stats::setNames(
          list(
            tr(
              "Nunca remova um preditor porque o EMV divergiu sob separação: você estaria jogando fora justamente a variável mais preditiva (Gelman et al., seção 16.3).",
              "Never drop a predictor because its MLE diverged under separation: you would be discarding the strongest predictor (Gelman et al., sec. 16.3)."
            ),
            tr(
              "Este app cobre GLMs binários e de contagem. Para respostas ordinais (chances proporcionais), multinomiais (softmax), soluções de canto (Tobit), censura e seleção amostral (Heckit), aguarde o próximo app do tema Regressão avançada e séries.",
              "This app covers binary and count GLMs. For ordinal outcomes (proportional odds), multinomial (softmax), corner solutions (Tobit), censoring and Heckit sample selection, see the upcoming app in Advanced regression and time series."
            )
          ),
          c(
            tr("Separação não é erro de modelo", "Separation is not a model flaw"),
            tr("Fronteira do app", "App scope")
          )
        )
      )
    )
  )
}

mod_alem_glm_server <- function(id, modo) {
  shiny::moduleServer(id, function(input, output, session) {
    deb_sep <- shiny::reactive({
      list(n_suc = input$n_suc_black, s = input$escala_cauchy)
    }) |> shiny::debounce(200)

    deb_irls <- shiny::reactive({
      list(t = input$iter_t, a0 = input$a0_irls, b0 = input$b0_irls)
    }) |> shiny::debounce(150)

    deb_prior <- shiny::reactive({
      list(fam = input$fam_prior, sa = input$sigma_a)
    }) |> shiny::debounce(150)

    res_sep <- shiny::reactive({
      p <- deb_sep()
      shiny::req(is.finite(p$n_suc), is.finite(p$s))
      d <- simular_separacao_gelman(n = 400L, n_sucessos_black = p$n_suc, semente = 1603L)
      comparar_separacao_glm(d, prior_scale = p$s)
    })

    res_irls <- shiny::reactive({
      p <- deb_irls()
      shiny::req(is.finite(p$t), is.finite(p$a0), is.finite(p$b0))
      d <- dados_cartao_af()
      executar_irls_logit(d$x, d$s, n_trials = d$n, b_init = c(p$a0, p$b0), max_iter = 8L)
    })

    res_prior <- shiny::reactive({
      p <- deb_prior()
      shiny::req(p$fam, is.finite(p$sa))
      if (identical(p$fam, "links")) return(list(familia = "links", df = curvas_ligacoes_bin(0, 1.5)))
      simular_prior_predictive(familia = p$fam, sigma_a = p$sa, n_sim = 2000L, semente = 2026L)
    })

    output$vb1_t <- shiny::renderText({
      if (identical(input$topico, "ligacoes_prior")) {
        if (identical(input$fam_prior, "links")) return(tr("Logit em η = 0", "Logit at η = 0"))
        return(if (identical(input$fam_prior, "logit")) tr("% em [0,05; 0,95]", "% in [0.05, 0.95]") else tr("Mediana de λ = e^α", "Median λ = e^α"))
      }
      if (identical(input$topico, "irls")) return(tr("α^(t) atual", "Current α^(t)"))
      tr("β̂_MLE (black)", "β̂_MLE (black)")
    })

    output$vb1_v <- shiny::renderText({
      if (identical(input$topico, "ligacoes_prior")) {
        r <- res_prior()
        if (identical(r$familia, "links")) return(fmt_num(stats::plogis(0), 3))
        if (identical(r$familia, "logit")) return(fmt_pct(mean(r$p0 >= 0.05 & r$p0 <= 0.95), 1))
        return(fmt_num(r$mediana, 2))
      }
      if (identical(input$topico, "irls")) {
        lin <- res_irls()$traj[input$iter_t + 1L, ]
        return(fmt_num(lin$alpha, 3))
      }
      fmt_num(res_sep()$b_black_mle, 2)
    })

    output$vb2_t <- shiny::renderText({
      if (identical(input$topico, "ligacoes_prior")) {
        if (identical(input$fam_prior, "links")) return(tr("Probit em η = 0", "Probit at η = 0"))
        return(if (identical(input$fam_prior, "logit")) tr("% extremos (<1% ou >99%)", "% extreme (<1% or >99%)") else tr("% com λ > 100", "% with λ > 100"))
      }
      if (identical(input$topico, "irls")) return(tr("β^(t) atual", "Current β^(t)"))
      tr("Wald vs. LRT (p-valor)", "Wald vs. LRT (p-value)")
    })

    output$vb2_v <- shiny::renderText({
      if (identical(input$topico, "ligacoes_prior")) {
        r <- res_prior()
        if (identical(r$familia, "links")) return(fmt_num(stats::pnorm(0), 3))
        if (identical(r$familia, "logit")) return(fmt_pct(mean(r$p0 < 0.01 | r$p0 > 0.99), 1))
        return(fmt_pct(r$frac_gt_100, 1))
      }
      if (identical(input$topico, "irls")) {
        lin <- res_irls()$traj[input$iter_t + 1L, ]
        return(fmt_num(lin$beta, 4))
      }
      r <- res_sep()
      paste0(fmt_p_app(r$p_wald_black), " / ", fmt_p_app(r$p_lrt_black))
    })

    output$vb3_t <- shiny::renderText({
      if (identical(input$topico, "ligacoes_prior")) {
        if (identical(input$fam_prior, "links")) return(tr("cloglog em η = 0", "cloglog at η = 0"))
        return(tr("Desvio-padrão σ_α", "Prior SD σ_α"))
      }
      if (identical(input$topico, "irls")) return(tr("log-verossimilhança", "log-likelihood"))
      tr("β̂ Cauchy (EP)", "Cauchy β̂ (SE)")
    })

    output$vb3_v <- shiny::renderText({
      if (identical(input$topico, "ligacoes_prior")) {
        if (identical(input$fam_prior, "links")) return(fmt_num(1 - exp(-1), 3))
        return(fmt_num(input$sigma_a, 1))
      }
      if (identical(input$topico, "irls")) {
        lin <- res_irls()$traj[input$iter_t + 1L, ]
        return(fmt_num(lin$ll, 2))
      }
      r <- res_sep()
      paste0(fmt_num(r$b_black_bayes, 2), " (", fmt_num(r$se_black_bayes, 2), ")")
    })

    output$tit_graf_alem <- shiny::renderText({
      if (identical(input$topico, "ligacoes_prior")) {
        if (identical(input$fam_prior, "links")) {
          return(tr("Funções de ligação inversas: logit, probit e log-log complementar",
                    "Inverse link functions: logit, probit and complementary log-log"))
        }
        return(tr("Simulação preditiva a priori na escala do desfecho", "Prior predictive simulation on the outcome scale"))
      }
      if (identical(input$topico, "irls")) {
        return(tr("Trajetória Newton-Raphson / IRLS nos contornos da log-verossimilhança", "Newton-Raphson / IRLS path on log-likelihood contours"))
      }
      tr("Efeito da separação: EMV (glm) vs. priori Cauchy (EM/IWLS)", "Effect of separation: MLE (glm) vs. Cauchy prior (EM/IWLS)")
    })

    output$tit_tab_alem <- shiny::renderText({
      if (identical(input$topico, "ligacoes_prior")) return(tr("Os três componentes da família exponencial nos GLMs", "The three exponential-family components in GLMs"))
      if (identical(input$topico, "irls")) return(tr("Iterações do algoritmo IRLS (dados do cartão de crédito)", "IRLS iterations (credit card data)"))
      tr("Comparação de coeficientes e erros-padrão: MLE vs. Cauchy", "Coefficient and SE comparison: MLE vs. Cauchy")
    })

    output$grafico_alem <- shiny::renderPlot({
      m <- modo()
      pal <- paleta_modo(m)

      if (identical(input$topico, "ligacoes_prior")) {
        r <- res_prior()
        if (identical(r$familia, "links")) {
          dl <- r$df
          df_l <- rbind(
            data.frame(eta = dl$eta, p = dl$logit, link = "Logit"),
            data.frame(eta = dl$eta, p = dl$probit, link = "Probit"),
            data.frame(eta = dl$eta, p = dl$cloglog, link = "cloglog")
          )
          cores_lk <- c(Logit = pal$destaque, Probit = pal$referencia, cloglog = pal$apoio)
          return(
            ggplot2::ggplot(df_l, ggplot2::aes(x = eta, y = p, colour = link, linetype = link)) +
              ggplot2::geom_vline(xintercept = 0, colour = pal$neutro, linetype = "dotted", linewidth = 0.7) +
              ggplot2::geom_hline(yintercept = 0.5, colour = pal$neutro, linetype = "dotted", linewidth = 0.7) +
              ggplot2::geom_line(linewidth = 1.15) +
              ggplot2::scale_colour_manual(values = cores_lk) +
              ggplot2::scale_linetype_manual(values = c(Logit = "solid", Probit = "dashed", cloglog = "dotdash")) +
              ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
              ggplot2::scale_y_continuous(limits = c(0, 1), labels = rotulos_eixo()) +
              ggplot2::labs(
                title = tr("Ligações inversas: logit, probit e cloglog", "Inverse links: logit, probit and cloglog"),
                subtitle = tr("Logit e probit são simétricas em 0,5; cloglog é assimétrica (0,632 em eta = 0)",
                              "Logit and probit are symmetric at 0.5; cloglog is asymmetric (0.632 at eta = 0)"),
                x = tr("Preditor linear (eta)", "Linear predictor (eta)"),
                y = tr("Probabilidade P(Y = 1)", "Probability P(Y = 1)"),
                colour = NULL, linetype = NULL,
                caption = tr("Gelman et al. (2013, seção 16.1) | Paleta viridis", "Gelman et al. (2013, sec. 16.1) | Viridis palette")
              ) +
              tema_grafico(m) +
              ggplot2::theme(legend.position = "bottom")
          )
        }
        if (identical(r$familia, "logit")) {
          df_h <- data.frame(val = r$p0)
          return(
            ggplot2::ggplot(df_h, ggplot2::aes(x = val)) +
              ggplot2::geom_histogram(bins = 30L, boundary = 0, fill = pal$destaque, colour = pal$fundo, alpha = 0.88) +
              ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
              ggplot2::coord_cartesian(xlim = c(0, 1)) +
              ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
              ggplot2::labs(
                title = tr("Priori implícita em P = inv_logit(α)", "Implied prior on P = inv_logit(α)"),
                subtitle = sprintf(tr("α ~ Normal(0, %s): prioris largas empilham massa em 0 e 1",
                                      "α ~ Normal(0, %s): wide priors pile mass near 0 and 1"), fmt_num(input$sigma_a, 1)),
                x = tr("Probabilidade P", "Probability P"),
                y = tr("Contagem (2.000 simulações)", "Count (2,000 draws)"),
                caption = tr("McElreath (2020, seção 11.1.1)", "McElreath (2020, sec. 11.1.1)")
              ) +
              tema_grafico(m)
          )
        }
        lam_show <- r$lam[r$lam <= stats::quantile(r$lam, 0.95)]
        df_h <- data.frame(val = lam_show)
        return(
          ggplot2::ggplot(df_h, ggplot2::aes(x = val)) +
            ggplot2::geom_histogram(bins = 35L, fill = pal$referencia, colour = pal$fundo, alpha = 0.88) +
            ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
            ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
            ggplot2::labs(
              title = tr("Priori implícita em λ = exp(α)", "Implied prior on λ = exp(α)"),
              subtitle = sprintf(tr("α ~ Normal(0, %s) — exibido até o percentil 95; %s acima de 100",
                                    "α ~ Normal(0, %s) — shown up to 95th percentile; %s above 100"),
                                 fmt_num(input$sigma_a, 1), fmt_pct(r$frac_gt_100, 1)),
              x = tr("Taxa esperada (lambda)", "Expected rate (lambda)"),
              y = tr("Contagem", "Count"),
              caption = tr("McElreath (2020, seção 11.2.1)", "McElreath (2020, sec. 11.2.1)")
            ) +
            tema_grafico(m)
        )
      }

      if (identical(input$topico, "irls")) {
        r <- res_irls()
        t_sel <- input$iter_t
        traj_sub <- r$traj[r$traj$iter <= t_sel, ]
        pt_atual <- traj_sub[nrow(traj_sub), ]
        ll_max_g <- max(r$contorno$ll)
        niveis_ll <- ll_max_g - c(0.3, 1.0, 2.5, 5, 10, 20, 40, 80, 140)
        return(
          ggplot2::ggplot() +
            ggplot2::geom_contour(
              data = r$contorno,
              ggplot2::aes(x = alpha, y = beta, z = ll),
              breaks = niveis_ll, colour = pal$neutro, linewidth = 0.65
            ) +
            ggplot2::geom_path(
              data = traj_sub, ggplot2::aes(x = alpha, y = beta),
              colour = pal$destaque, linewidth = 1.15
            ) +
            ggplot2::geom_point(
              data = traj_sub, ggplot2::aes(x = alpha, y = beta),
              colour = pal$destaque, size = 2.8
            ) +
            ggplot2::geom_point(
              data = pt_atual, ggplot2::aes(x = alpha, y = beta),
              colour = pal$linha, fill = pal$referencia, shape = 21, size = 4.2, stroke = 1.1
            ) +
            ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
            ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
            ggplot2::labs(
              title = paste0(tr("IRLS até a iteração t = ", "IRLS up to iteration t = "), t_sel),
              subtitle = tr("Superfície estritamente côncava garante convergência rápida ao EMV único",
                            "Strictly concave surface ensures rapid convergence to the unique MLE"),
              x = expression(alpha),
              y = expression(beta),
              caption = tr("Cartão de crédito (A&F, Tab. 15.1) | C&B (seção 12.6.4)", "Credit card (A&F, Table 15.1) | C&B (sec. 12.6.4)")
            ) +
            tema_grafico(m)
        )
      }

      # Separação: gráfico de coeficientes ± 2 EP (MLE truncado se explodir)
      r <- res_sep()
      tb <- r$tabela
      plot_df <- rbind(
        data.frame(termo = tb$termo, est = tb$mle_b, se = pmin(tb$mle_se, 8), metodo = "MLE (glm)"),
        data.frame(termo = tb$termo, est = tb$bayes_b, se = tb$bayes_se, metodo = "Cauchy (EM/IWLS)")
      )
      plot_df$termo <- factor(plot_df$termo, levels = rev(tb$termo))
      plot_df$est_lim <- pmax(pmin(plot_df$est, 6), -12)

      ggplot2::ggplot(plot_df, ggplot2::aes(x = est_lim, y = termo, colour = metodo)) +
        ggplot2::geom_vline(xintercept = 0, linetype = "dotted", colour = pal$neutro, linewidth = 0.8) +
        ggplot2::geom_errorbar(
          ggplot2::aes(xmin = pmax(est_lim - 2 * se, -14), xmax = pmin(est_lim + 2 * se, 8)),
          position = ggplot2::position_dodge(width = 0.45),
          width = 0.2, linewidth = 0.9, orientation = "y"
        ) +
        ggplot2::geom_point(
          position = ggplot2::position_dodge(width = 0.45),
          size = 3.6
        ) +
        ggplot2::scale_colour_manual(values = c("MLE (glm)" = pal$referencia, "Cauchy (EM/IWLS)" = pal$destaque)) +
        ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
        ggplot2::labs(
          title = tr("Estimativas (± 2 EP) sob separação ou quase-separação", "Estimates (± 2 SE) under separation or quasi-separation"),
          subtitle = sprintf(
            tr("Grupo black: %s/%s sucessos (c_black e intercepto divergem; janela [-12, 6])",
               "Black group: %s/%s successes (c_black & intercept diverge; [-12, 6] window)"),
            r$n_black_rep, r$n_black
          ),
          x = tr("Estimativa na escala logit", "Estimate on logit scale"),
          y = NULL, colour = NULL,
          caption = tr("Inspirado em Gelman et al. (2013, seção 16.3, Tab. 16.1)", "Inspired by Gelman et al. (2013, sec. 16.3, Table 16.1)")
        ) +
        tema_grafico(m) +
        ggplot2::theme(legend.position = "bottom")
    }, alt = function() {
      if (identical(input$topico, "ligacoes_prior")) {
        tr("Histograma da distribuição preditiva a priori na escala do desfecho.",
           "Histogram of the prior predictive distribution on the outcome scale.")
      } else if (identical(input$topico, "irls")) {
        tr("Contornos de log-verossimilhança com a trajetória do algoritmo Newton-Raphson / IRLS.",
           "Log-likelihood contours showing the Newton-Raphson / IRLS trajectory.")
      } else {
        tr("Gráfico comparando coeficientes e intervalos de MLE e priori Cauchy sob separação.",
           "Plot comparing MLE and Cauchy prior coefficients and intervals under separation.")
      }
    })

    output$nota_alem <- shiny::renderText({
      if (identical(input$topico, "ligacoes_prior")) {
        if (identical(input$fam_prior, "links")) {
          return(tr("A ligação cloglog = log[−log(1 − p)] é assimétrica e útil quando eventos raros surgem em taxas acumuladas de risco.",
                    "The cloglog link = log[−log(1 − p)] is asymmetric and useful when rare events arise from cumulative hazard rates."))
        }
        return(tr("Em ligações não lineares, prioris vagas na escala interna viram crenças extremas na escala dos dados.",
                  "Under nonlinear links, vague priors on the link scale imply extreme beliefs on the data scale."))
      }
      if (identical(input$topico, "irls")) {
        r <- res_irls()
        w_sub <- r$pesos[r$pesos$iter == input$iter_t, ]
        return(sprintf(
          tr("Na iteração t = %s: peso máximo w = %s (perto de p̂ = 0,5) e mínimo w = %s (extremos).",
             "At iteration t = %s: max weight w = %s (near p̂ = 0.5) and min weight w = %s (extremes)."),
          input$iter_t, fmt_num(max(w_sub$w), 2), fmt_num(min(w_sub$w), 3)
        ))
      }
      r <- res_sep()
      sprintf_p(
        tr("Efeito Hauck-Donner em c_black: Wald = %s (p = %s) vs. LRT = %s (p = %s).",
           "Hauck-Donner effect on c_black: Wald = %s (p = %s) vs. LRT = %s (p = %s)."),
        fmt_num(r$wald_black, 2), fmt_p_app(r$p_wald_black),
        fmt_num(r$lrt_black, 2), fmt_p_app(r$p_lrt_black)
      )
    })

    output$tabela_alem <- shiny::renderUI({
      if (identical(input$topico, "ligacoes_prior")) {
        df_g <- data.frame(
          fam = c("Normal", "Bernoulli / Binomial", "Poisson", tr("Gama", "Gamma")),
          suporte = c("ℝ", "{0, 1} / {0,…,n}", "{0, 1, 2,…}", "(0, ∞)"),
          can = c(tr("Identidade: μ", "Identity: μ"), "Logit: log[p/(1−p)]", "Log: log(λ)", tr("Recíproca: −1/μ", "Reciprocal: −1/μ")),
          alt = c("Log", "Probit, cloglog", tr("Raiz quadrada", "Square root"), "Log"),
          stringsAsFactors = FALSE
        )
        names(df_g) <- c(tr("Família", "Family"), tr("Suporte", "Support"),
                         tr("Ligação canônica", "Canonical link"), tr("Alternativas", "Alternatives"))
        return(tabela_html(df_g, c("", "", "", "leitura")))
      }

      if (identical(input$topico, "irls")) {
        trj <- res_irls()$traj
        df_t <- data.frame(
          t = as.character(trj$iter),
          a = fmt_num(trj$alpha, 4),
          b = fmt_num(trj$beta, 5),
          ll = fmt_num(trj$ll, 3),
          gn = ifelse(is.finite(trj$grad_norm), fmt_num(trj$grad_norm, 4), "—"),
          stringsAsFactors = FALSE
        )
        names(df_t) <- c("t", "α⁽ᵗ⁾", "β⁽ᵗ⁾", "log L", tr("‖escore‖", "‖score‖"))
        return(tabela_html(df_t, c("num", "num", "num", "num", "num")))
      }

      tb <- res_sep()$tabela
      df_s <- data.frame(
        termo = tb$termo,
        mle_b = fmt_num(tb$mle_b, 3),
        mle_se = fmt_num(tb$mle_se, 3),
        b_b = fmt_num(tb$bayes_b, 3),
        b_se = fmt_num(tb$bayes_se, 3),
        stringsAsFactors = FALSE
      )
      names(df_s) <- c(tr("Termo", "Term"), "β̂ MLE", tr("EP MLE", "MLE SE"), "β̂ Cauchy", tr("EP Cauchy", "Cauchy SE"))
      tabela_html(df_s, c("", "num", "num", "num", "num"))
    })
  })
}
