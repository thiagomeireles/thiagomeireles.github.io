# =============================================================================
# Script:  mod_alem_anova.R (Para ir além: Modelo normal hierárquico e shrinkage)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-14
#
# Entrada:
#   - Preset (oito escolas SAT-V, três escolas ou simulação com 5 grupos de
#     tamanhos desiguais), integração bayesiana em grade sobre p(τ | y) ou τ
#     fixo, priori para τ e tipo de visualização
# Saída:
#   - Value boxes, gráficos (intervalos com encolhimento, curvas E(θⱼ | τ, y)
#     da Fig. 5.6 ou densidade marginal p(τ | y) das Figs. 5.5 e 5.10), tabela
#     comparativa e cartões Entenda e Cuidados
# =============================================================================

mod_alem_anova_ui <- function(id) {
  ns <- shiny::NS(id)
  pr_lista <- presets_hierarquico()
  escolhas_pr <- stats::setNames(names(pr_lista), purrr::map_chr(pr_lista, "rotulo"))

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 340,
      shiny::selectInput(
        ns("preset_pp"),
        tr("Exemplo de Gelman et al. ou simulação", "Gelman et al. example or simulation"),
        choices = escolhas_pr,
        selected = "gelman_8_escolas"
      ),
      shiny::uiOutput(ns("nota_preset_pp")),
      shiny::conditionalPanel(
        condition = "input.preset_pp == 'sim_5_grupos'",
        ns = ns,
        shiny::sliderInput(
          ns("tau_real"),
          tr("DP verdadeiro entre médias (τ real)", "True between-group SD (true τ)"),
          min = 0, max = 15, value = 5, step = 0.5
        ),
        shiny::sliderInput(
          ns("sigma_ind"),
          tr("DP individual dentro dos grupos (σ_y)", "Within-group individual SD (σ_y)"),
          min = 2, max = 16, value = 8, step = 0.5
        ),
        shiny::actionButton(
          ns("sim_pp"),
          tr("Sortear 5 grupos desiguais", "Draw 5 unequal groups"),
          class = "btn-sm btn-primary mb-2"
        )
      ),
      shiny::radioButtons(
        ns("modo_tau"),
        tr("Tratamento da heterogeneidade τ", "Handling of heterogeneity τ"),
        choices = stats::setNames(
          c("bayes", "fixo"),
          c(
            tr("Bayesiano completo: integrar p(τ | y) (Eq. 5.21)", "Full Bayes: integrate p(τ | y) (Eq. 5.21)"),
            tr("Condicional em τ fixo (Eqs. 5.17 e 5.20)", "Conditional on fixed τ (Eqs. 5.17 & 5.20)")
          )
        ),
        selected = "bayes"
      ),
      shiny::conditionalPanel(
        condition = "input.modo_tau == 'bayes'",
        ns = ns,
        shiny::radioButtons(
          ns("priori_tau"),
          tr("Hiperpriori p(τ) (Seção 5.7)", "Hyperprior p(τ) (Section 5.7)"),
          choices = stats::setNames(
            c("uniforme", "half_cauchy"),
            c(
              tr("Uniforme p(τ) ∝ 1 (posteriori própria se J ≥ 3)", "Uniform p(τ) ∝ 1 (proper posterior for J ≥ 3)"),
              tr("Half-Cauchy(25) fracamente informativa", "Weakly informative Half-Cauchy(25)")
            )
          ),
          selected = "uniforme"
        )
      ),
      shiny::conditionalPanel(
        condition = "input.modo_tau == 'fixo'",
        ns = ns,
        shiny::sliderInput(
          ns("tau_pp"),
          tr("Heterogeneidade fixada τ", "Fixed heterogeneity τ"),
          min = 0.05, max = 30, value = 5, step = 0.25
        )
      ),
      shiny::radioButtons(
        ns("vis_pp"),
        tr("Visualização", "Plot view"),
        choices = stats::setNames(
          c("intervalos", "curvas_tau", "post_tau"),
          c(
            tr("Encolhimento e intervalos de 95%", "Shrinkage and 95% intervals"),
            tr("Curvas E(θⱼ | τ, y) em função de τ (Fig. 5.6)", "E(θⱼ | τ, y) curves across τ (Fig. 5.6)"),
            tr("Densidade marginal p(τ | y) (Figs. 5.5 e 5.10)", "Marginal density p(τ | y) (Figs. 5.5 & 5.10)")
          )
        ),
        selected = "intervalos"
      )
    ),
    bslib::layout_columns(
      fill = FALSE,
      bslib::value_box(
        title = tr("Pooling completo (τ = 0)", "Complete pooling (τ = 0)"),
        value = shiny::textOutput(ns("vb_pool")),
        shiny::textOutput(ns("vb_pool_sub")),
        theme = "primary"
      ),
      bslib::value_box(
        title = tr("Heterogeneidade entre grupos (τ)", "Between-group heterogeneity (τ)"),
        value = shiny::textOutput(ns("vb_tau")),
        shiny::textOutput(ns("vb_tau_sub")),
        theme = "info"
      ),
      bslib::value_box(
        title = tr("Grupo com maior encolhimento", "Most shrunk group"),
        value = shiny::textOutput(ns("vb_enc")),
        shiny::textOutput(ns("vb_enc_sub")),
        theme = NULL
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(shiny::textOutput(ns("titulo_graf_pp"))),
        bslib::card_body(shiny::plotOutput(ns("grafico_pp"), height = "380px"))
      ),
      bslib::card(
        bslib::card_header(tr("Sem pooling vs. agrupamento parcial", "No pooling vs. partial pooling")),
        bslib::card_body(
          shiny::uiOutput(ns("tabela_pp")),
          shiny::hr(),
          shiny::uiOutput(ns("leitura_pp"))
        )
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(texto_alem_anova())
      ),
      cartao_cuidados(tr("Cuidados", "Watch out"), cuidados_alem_anova())
    )
  )
}

mod_alem_anova_server <- function(id, modo) {
  shiny::moduleServer(id, function(input, output, session) {
    base_h <- shiny::reactiveVal(gerar_base_hierarquica())

    shiny::observeEvent(input$sim_pp, {
      base_h(gerar_base_hierarquica())
    }, ignoreInit = TRUE)

    tau_real_d <- shiny::reactive(input$tau_real) |> shiny::debounce(200)
    sigma_ind_d <- shiny::reactive(input$sigma_ind) |> shiny::debounce(200)
    tau_pp_d <- shiny::reactive(input$tau_pp) |> shiny::debounce(200)

    res_pp <- shiny::reactive({
      shiny::req(input$preset_pp, input$modo_tau)
      pr <- presets_hierarquico()[[input$preset_pp]]
      shiny::req(!is.null(pr))

      if (isTRUE(pr$simulado)) {
        shiny::req(is.finite(tau_real_d()), is.finite(sigma_ind_d()))
        sim <- montar_dados_sim_hier(base_h(), mu_verdadeiro = 50, tau_real = tau_real_d(), sigma_y = sigma_ind_d())
        y_uso <- sim$y
        s_uso <- sim$sigma
        n_uso <- sim$n
      } else {
        y_uso <- pr$y
        s_uso <- pr$sigma
        n_uso <- pr$n
      }

      tau_f <- if (is.finite(tau_pp_d())) tau_pp_d() else 5
      pri_uso <- if (!is.null(input$priori_tau)) input$priori_tau else "uniforme"

      calcular_hierarquico_normal(
        y = y_uso,
        sigma = s_uso,
        nomes = pr$nomes,
        nomes_curtos = pr$nomes_curtos,
        n_grupos = n_uso,
        modo_tau = input$modo_tau,
        priori = pri_uso,
        escala_hc = pr$escala_hc,
        tau_fixo = tau_f,
        tau_max = pr$tau_max,
        corte_destaque = pr$corte_destaque
      )
    })

    output$nota_preset_pp <- shiny::renderUI({
      pr <- presets_hierarquico()[[input$preset_pp]]
      shiny::req(!is.null(pr))
      shiny::p(class = "small text-muted mb-2", pr$nota)
    })

    output$vb_pool <- shiny::renderText({
      r <- res_pp()
      sprintf("%s (EP %s)", fmt_num(r$mu_pool, 2), fmt_num(r$se_pool, 2))
    })

    output$vb_pool_sub <- shiny::renderText({
      r <- res_pp()
      sprintf_p(
        tr("χ² homog. = %s (gl = %d, valor-p = %s)", "Homog. χ² = %s (df = %d, p-value = %s)"),
        fmt_num(r$chi2_homog, 2), r$gl_homog, fmt_p_app(r$p_homog)
      )
    })

    output$vb_tau <- shiny::renderText({
      r <- res_pp()
      if (identical(r$modo_tau, "fixo")) {
        sprintf(tr("τ fixo = %s", "Fixed τ = %s"), fmt_num(r$tau_fixo, 2))
      } else {
        sprintf(tr("mediana = %s", "median = %s"), fmt_num(r$tau_mediana, 2))
      }
    })

    output$vb_tau_sub <- shiny::renderText({
      r <- res_pp()
      nota_anova <- if (r$tau2_anova_bruto < 0) {
        tr("τ̂²_ANOVA < 0", "τ̂²_ANOVA < 0")
      } else {
        sprintf("τ̂_ANOVA = %s", fmt_num(sqrt(r$tau2_anova_bruto), 2))
      }
      if (identical(r$modo_tau, "fixo")) {
        sprintf("μ̂(τ) = %s | %s", fmt_num(r$mu_ref, 2), nota_anova)
      } else {
        sprintf(
          "%s %s | %s",
          tr("int. a posteriori 95%", "95% posterior int."),
          fmt_ic(r$tau_ic[1], r$tau_ic[2], 1),
          nota_anova
        )
      }
    })

    output$vb_enc <- shiny::renderText({
      r <- res_pp()
      tb <- r$tabela
      idx <- which.max(abs(tb$sem_pooling - tb$mediana_parcial))
      sprintf(
        "%s: %s → %s",
        as.character(tb$curto[idx]),
        fmt_num(tb$sem_pooling[idx], 1),
        fmt_num(tb$mediana_parcial[idx], 1)
      )
    })

    output$vb_enc_sub <- shiny::renderText({
      r <- res_pp()
      tb <- r$tabela
      idx <- which.max(abs(tb$sem_pooling - tb$mediana_parcial))
      if (is.finite(r$corte_destaque) && is.finite(tb$prob_acima[1])) {
        sprintf(
          "P(θ_%s > %s | y) = %s (%s: 50%%)",
          as.character(tb$curto[1]),
          fmt_num(r$corte_destaque, 0),
          fmt_pct(tb$prob_acima[1], 1),
          tr("separado", "unpooled")
        )
      } else {
        sprintf(
          tr("Peso de encolhimento Bⱼ = %s", "Shrinkage weight Bⱼ = %s"),
          fmt_pct(tb$peso_b[idx], 1)
        )
      }
    })

    output$titulo_graf_pp <- shiny::renderText({
      vis <- input$vis_pp
      if (identical(vis, "curvas_tau")) {
        tr("Médias posteriores condicionais E(θⱼ | τ, y) por τ (Gelman et al., Fig. 5.6)", "Conditional posterior means E(θⱼ | τ, y) across τ (Gelman et al., Fig. 5.6)")
      } else if (identical(vis, "post_tau")) {
        tr("Densidade marginal a posteriori p(τ | y) (Gelman et al., Figs. 5.5 e 5.10)", "Marginal posterior density p(τ | y) (Gelman et al., Figs. 5.5 & 5.10)")
      } else {
        tr("Sem pooling vs. agrupamento parcial hierárquico (intervalos de 95%)", "No pooling vs. hierarchical partial pooling (95% intervals)")
      }
    })

    output$grafico_pp <- shiny::renderPlot({
      r <- res_pp()
      p <- paleta_modo(modo())
      vis <- input$vis_pp

      if (identical(vis, "curvas_tau")) {
        cores_j <- cores_viridis(r$j_tot, modo())
        tau_ref <- if (identical(r$modo_tau, "fixo")) r$tau_fixo else r$tau_mediana

        ggplot2::ggplot(r$curvas_tau, ggplot2::aes(x = tau, y = esperanca, colour = grupo)) +
          ggplot2::geom_vline(xintercept = tau_ref, colour = p$referencia, linetype = "dashed", linewidth = 0.9) +
          ggplot2::geom_line(linewidth = 1.0) +
          ggplot2::scale_colour_manual(values = cores_j) +
          ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          ggplot2::labs(
            title = tr("De τ = 0 (pooling completo) a τ grande (sem pooling)", "From τ = 0 (complete pooling) to large τ (no pooling)"),
            x = expression(tau),
            y = expression(E(theta[j] * " | " * tau * ", " * y)),
            colour = NULL,
            caption = com_cores(
              tr(
                "Tracejado {referencia}: τ ativo (fixado ou mediana a posteriori).",
                "{Referencia} dashed line: active τ (fixed value or posterior median)."
              ),
              modo()
            )
          ) +
          tema_grafico(modo()) +
          ggplot2::theme(legend.position = "top")
      } else if (identical(vis, "post_tau")) {
        gt <- r$grade_tau
        df_ic_tau <- gt[gt$tau >= r$tau_ic[1] & gt$tau <= r$tau_ic[2], , drop = FALSE]
        # Escala visual da priori na janela quando uniforme para referência
        escala_pri <- if (identical(r$priori, "half_cauchy")) gt$dens_pri else rep(max(gt$dens_post) * 0.18, nrow(gt))
        df_pri <- data.frame(tau = gt$tau, dens = escala_pri)

        ggplot2::ggplot(gt, ggplot2::aes(x = tau, y = dens_post)) +
          ggplot2::geom_area(data = df_ic_tau, fill = p$destaque, alpha = 0.28) +
          ggplot2::geom_line(data = df_pri, ggplot2::aes(x = tau, y = dens), colour = p$apoio, linetype = "dotted", linewidth = 0.95) +
          ggplot2::geom_line(colour = p$destaque, linewidth = 1.15) +
          ggplot2::geom_vline(xintercept = r$tau_mediana, colour = p$referencia, linetype = "dashed", linewidth = 0.95) +
          ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          ggplot2::labs(
            title = sprintf(
              tr("Mediana de τ = %s | intervalo de 95%% = %s", "Median τ = %s | 95%% interval = %s"),
              fmt_num(r$tau_mediana, 2), fmt_ic(r$tau_ic[1], r$tau_ic[2], 1)
            ),
            subtitle = if (r$tau_ic[2] > r$tau_vis) {
              tr(
                "Posteriori; o limite superior passa da janela e a cauda continua além do eixo",
                "Posterior; the upper limit lies beyond the window and the tail continues past the axis"
              )
            } else {
              NULL
            },
            x = expression(tau),
            y = expression(p(tau * " | " * y)),
            caption = com_cores(
              tr(
                "Curva e área {destaque_pl}: p(τ | y) e intervalo de 95%. Tracejado {referencia}: mediana. Pontilhado {apoio}: priori.",
                "{Destaque} curve and area: p(τ | y) and 95% interval. {Referencia} dashed: median. {Apoio} dotted: prior."
              ),
              modo()
            )
          ) +
          tema_grafico(modo())
      } else {
        tb <- r$tabela
        rot_sem <- tr("Sem pooling (± 1,96 EP)", "No pooling (± 1.96 SE)")
        rot_par <- if (identical(r$modo_tau, "fixo")) {
          tr("Agrupamento parcial (τ fixo)", "Partial pooling (fixed τ)")
        } else {
          tr("Hierárquico (integrado em τ)", "Hierarchical (integrated over τ)")
        }

        niveis_g <- rev(levels(tb$grupo))
        df_p <- data.frame(
          grupo = factor(rep(as.character(tb$grupo), 2L), levels = niveis_g),
          tipo = factor(c(rep(rot_sem, nrow(tb)), rep(rot_par, nrow(tb))), levels = c(rot_sem, rot_par)),
          centro = c(tb$sem_pooling, tb$mediana_parcial),
          inf = c(tb$sem_inf, tb$parcial_inf),
          sup = c(tb$sem_sup, tb$parcial_sup),
          stringsAsFactors = FALSE
        )

        ggplot2::ggplot(df_p, ggplot2::aes(x = centro, y = grupo, colour = tipo)) +
          ggplot2::geom_vline(xintercept = r$mu_pool, colour = p$referencia, linetype = "dashed", linewidth = 0.95) +
          ggplot2::geom_errorbar(
            ggplot2::aes(xmin = inf, xmax = sup),
            width = 0.28,
            linewidth = 0.95,
            orientation = "y",
            position = ggplot2::position_dodge(width = 0.55)
          ) +
          ggplot2::geom_point(size = 2.8, position = ggplot2::position_dodge(width = 0.55)) +
          ggplot2::scale_colour_manual(values = c(p$secundario, p$destaque)) +
          ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
          ggplot2::labs(
            title = tr("Grupos com maior erro-padrão encolhem mais para o centro", "Groups with larger standard error shrink more toward the center"),
            x = expression(theta[j]),
            y = NULL,
            colour = NULL,
            caption = com_cores(
              tr(
                "Tracejado {referencia}: pooling completo (τ = 0). Em destaque {destaque}: estimativa parcial / hierárquica.",
                "{Referencia} dashed line: complete pooling (τ = 0). {Destaque}: partial / hierarchical estimate."
              ),
              modo()
            )
          ) +
          tema_grafico(modo()) +
          ggplot2::theme(legend.position = "top")
      }
    }, alt = shiny::reactive({
      r <- res_pp()
      sprintf(
        tr(
          "Modelo hierárquico normal com %d grupos: pooling completo = %s e mediana de τ = %s.",
          "Hierarchical normal model with %d groups: complete pooling = %s and median τ = %s."
        ),
        r$j_tot, fmt_num(r$mu_pool, 2), fmt_num(r$tau_mediana, 2)
      )
    }))

    output$tabela_pp <- shiny::renderUI({
      r <- res_pp()
      tb <- r$tabela
      tem_n <- any(!is.na(tb$n))

      df_out <- data.frame(
        Grupo = as.character(tb$curto),
        Y = fmt_num(tb$sem_pooling, 1),
        EP = fmt_num(tb$sigma, 1),
        PesoB = fmt_pct(tb$peso_b, 0),
        Mediana = fmt_num(tb$mediana_parcial, 1),
        IC = purrr::map2_chr(tb$parcial_inf, tb$parcial_sup, \(a, b) fmt_ic(a, b, 1)),
        stringsAsFactors = FALSE
      )

      if (tem_n) {
        df_out <- cbind(
          Grupo = df_out$Grupo,
          n = as.character(tb$n),
          df_out[, -1, drop = FALSE],
          stringsAsFactors = FALSE
        )
        names(df_out) <- c(
          tr("Grupo", "Group"),
          "nⱼ",
          "ȳⱼ",
          "σⱼ",
          "Bⱼ",
          tr("Parcial", "Partial"),
          tr("Int. 95%", "95% int.")
        )
        tabela_html(df_out, c("", "num", "num", "num", "num", "num", "num"))
      } else {
        names(df_out) <- c(
          tr("Grupo", "Group"),
          "yⱼ",
          "σⱼ",
          "Bⱼ",
          tr("Mediana", "Median"),
          tr("Int. 95%", "95% int.")
        )
        tabela_html(df_out, c("", "num", "num", "num", "num", "num"))
      }
    })

    output$leitura_pp <- shiny::renderUI({
      r <- res_pp()
      shiny::p(
        class = "small text-muted mb-0",
        sprintf(
          tr(
            "Bⱼ = σⱼ²/(σⱼ² + τ²) mede a fração de encolhimento rumo a μ̂ = %s: Bⱼ próximo de 100%% aproxima o pooling completo; Bⱼ próximo de 0%% mantém a estimativa separada.",
            "Bⱼ = σⱼ²/(σⱼ² + τ²) measures the shrinkage fraction toward μ̂ = %s: Bⱼ near 100%% approaches complete pooling; Bⱼ near 0%% preserves the separate estimate."
          ),
          fmt_num(r$mu_ref, 2)
        )
      )
    })
  })
}
