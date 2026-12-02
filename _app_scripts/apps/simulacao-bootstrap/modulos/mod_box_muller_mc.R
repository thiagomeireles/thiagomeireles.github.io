# =============================================================================
# Script:  mod_box_muller_mc.R (Aba 2: transformação de Box-Müller e integração
#          / verificação por Monte Carlo)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-02
#
# Entrada:
#   - objetos e funções de _app_scripts/apps/simulacao-bootstrap/modulos/dados.R
# Saída:
#   - funções mod_box_muller_mc_ui() e mod_box_muller_mc_server()
# =============================================================================

texto_box_muller_mc <- function() {
  tr(
    shiny::withMathJax(
      shiny::p(
        "Nem todo modelo contínuo permite explicitar \\(F_X^{-1}(u)\\) por funções elementares. A distribuição normal",
        "é o caso clássico: como \\(\\Phi(z) = \\int_{-\\infty}^{z} (2\\pi)^{-1/2} e^{-t^2/2}\\,dt\\) não possui",
        "primitiva algébrica fechada, Box e Muller (1958) contornaram a inversão unidimensional mapeando pares",
        "independentes \\((U_1, U_2)\\) em \\((0, 1)^2\\) para coordenadas polares (Morettin e Bussab, seção 9.3,",
        "eq. 9.6 e Prob. 22; Casella e Berger, Ex. 5.6.4). Com raio \\(R = \\sqrt{-2 \\ln U_1}\\) e ângulo",
        "\\(\\Theta = 2\\pi U_2\\), as projeções \\(Z_1 = R \\cos \\Theta\\) e \\(Z_2 = R \\sin \\Theta\\) seguem",
        "exatamente normais padrão independentes, e \\(X = \\mu + \\sigma Z_1\\) gera qualquer \\(N(\\mu, \\sigma^2)\\)."
      ),
      shiny::p(
        "A geração computacional viabiliza a integração de Monte Carlo (Morettin e Bussab, seções 9.1 e 9.5,",
        "Ex. 9.18; Casella e Berger, seção 5.6, eq. 5.6.4): qualquer probabilidade \\(p = P(X \\in A)\\) ou esperança",
        "\\(\\theta = E[g(X)]\\) é aproximada pela média \\(\\hat{\\theta}_M = M^{-1} \\sum_{m=1}^{M} g(X_m)\\) sobre",
        "\\(M\\) réplicas independentes. Pela Lei dos Grandes Números e pelo Teorema Central do Limite (Casella e",
        "Berger, seção 5.5, Teos. 5.5.2, 5.5.9 e 5.5.14), \\(\\hat{\\theta}_M\\) flutua em torno de \\(\\theta\\) com",
        "erro padrão \\(\\text{EP}_{\\text{MC}} = s_g / \\sqrt{M}\\). Posto de outra forma, dividir a incerteza",
        "numérica por \\(10\\) exige multiplicar \\(M\\) por \\(100\\), mas permite mensurar propriedades de amostras",
        "finitas sem expressão analítica simples, como a cobertura efetiva do intervalo \\(t\\) sob assimetria acentuada.",
        "Agresti e Finlay (seção 5.3) chamam o intervalo \\(t\\) de robusto à falta de normalidade sobretudo quando",
        "\\(n\\) passa de cerca de 15; a simulação mostra o que acontece abaixo disso."
      ),
      shiny::p(
        shiny::strong("Experimente:"),
        "selecione a cobertura do intervalo \\(t\\) sob \\(\\text{Exp}(\\beta)\\) com \\(n = 12\\) e deslize \\(M\\) de",
        "\\(200\\) até \\(4.000\\). As mesmas trajetórias se estendem e estabilizam perto de \\(90{,}6\\%\\), abaixo",
        "do nível nominal de \\(95\\%\\): elevar \\(M\\) reduz apenas o ruído da simulação sobre a subcobertura de",
        "\\(n = 12\\), sem alterar o tamanho amostral."
      )
    ),
    shiny::withMathJax(
      shiny::p(
        "Not every continuous model admits a closed-form elementary expression for \\(F_X^{-1}(u)\\). The normal",
        "distribution is the classic case: because \\(\\Phi(z) = \\int_{-\\infty}^{z} (2\\pi)^{-1/2} e^{-t^2/2}\\,dt\\)",
        "lacks an algebraic antiderivative, Box and Muller (1958) bypassed one-dimensional inversion by mapping",
        "independent pairs \\((U_1, U_2)\\) on \\((0, 1)^2\\) into polar coordinates (Morettin and Bussab, section 9.3,",
        "eq. 9.6 and Prob. 22; Casella and Berger, Ex. 5.6.4). With radius \\(R = \\sqrt{-2 \\ln U_1}\\) and angle",
        "\\(\\Theta = 2\\pi U_2\\), the projections \\(Z_1 = R \\cos \\Theta\\) and \\(Z_2 = R \\sin \\Theta\\) are",
        "exact, independent standard normals, and \\(X = \\mu + \\sigma Z_1\\) yields any \\(N(\\mu, \\sigma^2)\\)."
      ),
      shiny::p(
        "Sampling on a computer enables Monte Carlo integration (Morettin and Bussab, sections 9.1 and 9.5, Ex. 9.18;",
        "Casella and Berger, section 5.6, eq. 5.6.4): any probability \\(p = P(X \\in A)\\) or expectation",
        "\\(\\theta = E[g(X)]\\) is approximated by the sample average",
        "\\(\\hat{\\theta}_M = M^{-1} \\sum_{m=1}^{M} g(X_m)\\) across \\(M\\) independent replications. By the Law of",
        "Large Numbers and the Central Limit Theorem (Casella and Berger, section 5.5, Thms. 5.5.2, 5.5.9 and 5.5.14),",
        "\\(\\hat{\\theta}_M\\) fluctuates around \\(\\theta\\) with standard error",
        "\\(\\text{SE}_{\\text{MC}} = s_g / \\sqrt{M}\\). Put differently, cutting simulation error by a factor of",
        "\\(10\\) requires \\(100\\) times as many replications, yet makes it straightforward to evaluate finite-sample",
        "behavior that lacks a simple closed form, such as the actual coverage of Student's \\(t\\) interval under",
        "strong skewness. Agresti and Finlay (section 5.3) call the \\(t\\) interval robust to non-normality mainly",
        "once \\(n\\) exceeds about 15; the simulation shows what happens below that."
      ),
      shiny::p(
        shiny::strong("Try it:"),
        "select the \\(t\\)-interval coverage under \\(\\text{Exp}(\\beta)\\) with \\(n = 12\\) and slide \\(M\\) from",
        "\\(200\\) to \\(4,000\\). The exact same paths extend and settle near \\(90.6\\%\\), below the nominal",
        "\\(95\\%\\) level: raising \\(M\\) shrinks simulation noise around the finite-sample undercoverage at",
        "\\(n = 12\\) without changing the sample size."
      )
    )
  )
}

cuidados_box_muller_mc <- function() {
  tr(
    c(
      "Box-Müller é exato, não aproximação assintótica" = paste(
        "ao contrário da soma de 12 uniformes motivada pelo Teorema Central do Limite, Z₁ e Z₂ seguem N(0, 1)",
        "exatamente sempre que U₁ e U₂ forem uniformes independentes em (0, 1) (Box e Muller, 1958; Casella e Berger, Ex. 5.6.4)."
      ),
      "Número de réplicas M ≠ tamanho amostral n" = paste(
        "M reduz exclusivamente a incerteza numérica do simulador (EP_MC = s_g / √M); no estudo do intervalo t com",
        "n = 12, elevar M para 5.000 mantém n = 12 fixo e não aproxima a cobertura de 95%."
      ),
      "Reporte sempre o erro padrão de Monte Carlo" = paste(
        "com M = 100 e uma probabilidade próxima de 0,5, a margem 1,96 · EP_MC atinge quase ±10 pontos percentuais;",
        "interpretar resultados de simulação sem EP_MC confunde ruído numérico com propriedade do estimador."
      )
    ),
    c(
      "Box-Muller is exact, not an asymptotic approximation" = paste(
        "unlike summing 12 uniforms via the Central Limit Theorem, Z₁ and Z₂ follow N(0, 1) exactly whenever",
        "U₁ and U₂ are independent uniforms on (0, 1) (Box and Muller, 1958; Casella and Berger, Ex. 5.6.4)."
      ),
      "Monte Carlo replications M ≠ sample size n" = paste(
        "M shrinks only numerical simulation noise (SE_MC = s_g / √M); in the n = 12 t-interval study, raising M",
        "to 5,000 leaves n = 12 unchanged and does not push coverage toward 95%."
      ),
      "Always report the Monte Carlo standard error" = paste(
        "with M = 100 and a probability near 0.5, the margin 1.96 · SE_MC reaches nearly ±10 percentage points;",
        "interpreting simulation output without SE_MC mistakes numerical noise for estimator behavior."
      )
    )
  )
}

mod_box_muller_mc_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 315,
      shiny::selectInput(
        ns("cenario"), tr("Problema de Monte Carlo", "Monte Carlo problem"),
        choices = stats::setNames(
          c("box_muller", "pi_circulo", "cobertura_t"),
          c(
            tr("Box-Müller: cauda P(X > c) em N(μ, σ²)", "Box-Muller: tail P(X > c) in N(μ, σ²)"),
            tr("Integração geométrica: estimar π no círculo", "Geometric integration: estimate π in circle"),
            tr("Cobertura real do IC t sob Exp(β) (n = 12)", "True t-CI coverage under Exp(β) (n = 12)")
          )
        )
      ),
      shiny::uiOutput(ns("controles_cenario")),
      shiny::hr(),
      shiny::sliderInput(
        ns("m_rep"), tr("Réplicas de Monte Carlo (M)", "Monte Carlo replications (M)"),
        min = 100, max = 5000, value = 1000, step = 100, sep = sep_milhar()
      ),
      shiny::sliderInput(
        ns("n_traj"), tr("Trajetórias simultâneas", "Simultaneous paths"),
        min = 1, max = 8, value = 5, step = 1
      ),
      shiny::actionButton(
        ns("rodar"), tr("Sortear novas réplicas", "Draw fresh replications"),
        class = "btn-primary", icon = shiny::icon("play")
      )
    ),
    bslib::layout_columns(
      fill = FALSE,
      bslib::value_box(
        title = tr("Valor de referência θ", "Reference value θ"),
        value = shiny::textOutput(ns("vb_alvo")),
        shiny::textOutput(ns("vb_alvo_sub")),
        theme = "primary"
      ),
      bslib::value_box(
        title = tr("Estimativa de Monte Carlo θ̂_M (1ª traj.)", "Monte Carlo estimate θ̂_M (1st path)"),
        value = shiny::textOutput(ns("vb_est")),
        shiny::textOutput(ns("vb_est_sub")),
        theme = "info"
      ),
      bslib::value_box(
        title = tr("Erro padrão de Monte Carlo (EP_MC)", "Monte Carlo standard error (SE_MC)"),
        value = shiny::textOutput(ns("vb_ep")),
        shiny::textOutput(ns("vb_ep_sub")),
        theme = NULL
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(5, 7)),
      bslib::card(full_screen = TRUE, bslib::card_body(shiny::plotOutput(ns("grafico_mecanismo"), height = "400px"))),
      bslib::card(full_screen = TRUE, bslib::card_body(shiny::plotOutput(ns("grafico_convergencia"), height = "400px")))
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(bslib::card_header(rotulo_entenda()), bslib::card_body(texto_box_muller_mc())),
      cartao_cuidados(tr("Cuidados", "Watch out"), cuidados_box_muller_mc())
    )
  )
}

mod_box_muller_mc_server <- function(id, modo = shiny::reactive("light")) {
  shiny::moduleServer(id, function(input, output, session) {

    output$controles_cenario <- shiny::renderUI({
      shiny::req(input$cenario)
      if (identical(input$cenario, "box_muller")) {
        shiny::tagList(
          shiny::sliderInput(
            session$ns("mu"), tr("Média μ", "Mean μ"),
            min = -5, max = 5, value = shiny::isolate(input$mu) %||% 0, step = 0.5
          ),
          shiny::sliderInput(
            session$ns("sigma"), tr("Desvio padrão σ", "Standard deviation σ"),
            min = 0.5, max = 4, value = shiny::isolate(input$sigma) %||% 1, step = 0.25
          ),
          shiny::sliderInput(
            session$ns("corte"), tr("Ponto de corte c para P(X > c)", "Cutoff c for P(X > c)"),
            min = -3, max = 6, value = shiny::isolate(input$corte) %||% 1.5, step = 0.25
          )
        )
      } else if (identical(input$cenario, "pi_circulo")) {
        shiny::helpText(tr(
          "Sorteia (U₁, U₂) em [0, 1]²; a fração com U₁² + U₂² ≤ 1 tem esperança π/4, de modo que 4·p̂ estima π (Morettin e Bussab, Prob. 5.49 e seção 9.1).",
          "Draws (U₁, U₂) on [0, 1]²; the fraction with U₁² + U₂² ≤ 1 has expectation π/4, so 4·p̂ estimates π (Morettin and Bussab, Prob. 5.49 and section 9.1)."
        ))
      } else {
        shiny::tagList(
          shiny::sliderInput(
            session$ns("beta_exp"), tr("Escala / média β de Exp(β)", "Scale / mean β of Exp(β)"),
            min = 0.5, max = 5, value = shiny::isolate(input$beta_exp) %||% 2, step = 0.5
          ),
          shiny::helpText(tr(
            "Em cada réplica sorteiam-se n = 12 valores de Exp(β) e verifica-se se x̄ ± t_(0,975; 11) · s/√12 cobre β (nível nominal de 95%; pivô invariante em β).",
            "Each replication draws n = 12 values from Exp(β) and checks whether x̄ ± t_(0.975, 11) · s/√12 covers β (95% nominal level; pivot invariant in β)."
          ))
        )
      }
    })

    base_mc <- shiny::reactive({
      input$rodar
      shiny::req(input$cenario)
      gerar_base_monte_carlo(cenario = input$cenario, m_max = 5000L, n_traj_max = 8L, n_t = 12L)
    })

    params_mc <- shiny::reactive({
      shiny::req(is.finite(input$m_rep), is.finite(input$n_traj))
      list(
        m_rep = as.integer(input$m_rep),
        n_traj = as.integer(input$n_traj),
        mu = if (!is.null(input$mu) && is.finite(input$mu)) input$mu else 0,
        sigma = if (!is.null(input$sigma) && is.finite(input$sigma)) input$sigma else 1,
        corte = if (!is.null(input$corte) && is.finite(input$corte)) input$corte else 1.5,
        beta_exp = if (!is.null(input$beta_exp) && is.finite(input$beta_exp)) input$beta_exp else 2
      )
    }) |> shiny::debounce(250)

    sim <- shiny::reactive({
      pr <- params_mc()
      avaliar_monte_carlo(
        base = base_mc(),
        m_rep = pr$m_rep,
        n_traj = pr$n_traj,
        mu = pr$mu, sigma = pr$sigma, corte = pr$corte, beta_exp = pr$beta_exp
      )
    })

    output$vb_alvo <- shiny::renderText({
      s <- sim()
      if (identical(s$cenario, "pi_circulo")) fmt_num(s$alvo, 4) else paste0(fmt_num(s$alvo, 4), " (", fmt_pct(s$alvo, 1), ")")
    })

    output$vb_alvo_sub <- shiny::renderText({
      s <- sim()
      if (identical(s$cenario, "cobertura_t")) {
        tr(
          "Simulado com milhões de réplicas; nível nominal: 95,0%",
          "Simulated with millions of replications; nominal level: 95.0%"
        )
      } else if (identical(s$cenario, "pi_circulo")) {
        tr("4 × área do quarto de círculo (π/4)", "4 × quarter-circle area (π/4)")
      } else {
        tr("Valor exato por 1 − Φ((c − μ)/σ)", "Exact value from 1 − Φ((c − μ)/σ)")
      }
    })

    output$vb_est <- shiny::renderText({
      s <- sim()
      if (identical(s$cenario, "pi_circulo")) fmt_num(s$est1, 4) else paste0(fmt_num(s$est1, 4), " (", fmt_pct(s$est1, 1), ")")
    })

    output$vb_est_sub <- shiny::renderText({
      s <- sim()
      sprintf(tr("Erro |θ̂_M − θ| = %s", "Error |θ̂_M − θ| = %s"), fmt_num(abs(s$est1 - s$alvo), 4))
    })

    output$vb_ep <- shiny::renderText({
      s <- sim()
      fmt_num(s$ep_mc, 4)
    })

    output$vb_ep_sub <- shiny::renderText({
      s <- sim()
      ic <- s$est1 + c(-1.96, 1.96) * s$ep_mc
      sprintf(tr("Faixa MC 95%%: %s", "95%% MC band: %s"), fmt_intervalo(ic[1], ic[2], 4))
    })

    output$grafico_mecanismo <- shiny::renderPlot({
      s <- sim()
      p <- paleta_modo(modo())
      d <- s$detalhe

      if (identical(s$cenario, "box_muller")) {
        n_pts <- min(1200L, length(d$x))
        df_bm <- data.frame(
          x = d$x[seq_len(n_pts)],
          y = (d$mu + d$sigma * d$z2)[seq_len(n_pts)],
          cauda = ifelse(d$x[seq_len(n_pts)] > d$corte, "sim", "nao")
        )
        ggplot2::ggplot(df_bm, ggplot2::aes(x = x, y = y, colour = cauda)) +
          ggplot2::geom_point(alpha = 0.55, size = 1.6) +
          ggplot2::geom_vline(xintercept = d$corte, colour = paleta_modo(modo())$referencia, linetype = "dashed", linewidth = 0.95) +
          ggplot2::scale_colour_manual(values = c(sim = paleta_modo(modo())$referencia, nao = paleta_modo(modo())$destaque)) +
          ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          ggplot2::coord_fixed(ratio = 1) +
          tema_grafico(modo()) +
          ggplot2::labs(
            title = tr("Par normal (Box-Müller)", "Normal pair (Box-Muller)"),
            subtitle = sprintf(
              com_cores(tr("{Referencia}: cauda > %s (%s)", "{Referencia}: tail > %s (%s)"), modo()),
              fmt_num(d$corte, 2), fmt_pct(s$est1, 1)
            ),
            x = expression(X[1] == mu + sigma * Z[1]),
            y = expression(X[2] == mu + sigma * Z[2]),
            caption = tr(
              "Box e Muller (1958); Morettin e Bussab, Ex. 9.19",
              "Box and Muller (1958); Morettin and Bussab, Ex. 9.19"
            )
          )
      } else if (identical(s$cenario, "pi_circulo")) {
        n_pts <- min(1500L, length(d$u1))
        df_pi <- data.frame(
          u1 = d$u1[seq_len(n_pts)],
          u2 = d$u2[seq_len(n_pts)],
          dentro = ifelse(d$dentro[seq_len(n_pts)], "sim", "nao")
        )
        ang <- seq(0, pi / 2, length.out = 200L)
        arco <- data.frame(u1 = cos(ang), u2 = sin(ang))

        ggplot2::ggplot() +
          ggplot2::geom_point(
            data = df_pi,
            ggplot2::aes(x = u1, y = u2, colour = dentro),
            alpha = 0.55, size = 1.6
          ) +
          ggplot2::geom_path(data = arco, ggplot2::aes(x = u1, y = u2), colour = p$linha, linewidth = 1.0) +
          ggplot2::scale_colour_manual(values = c(sim = paleta_modo(modo())$destaque, nao = p$neutro)) +
          ggplot2::scale_x_continuous(limits = c(0, 1), labels = rotulos_eixo()) +
          ggplot2::scale_y_continuous(limits = c(0, 1), labels = rotulos_eixo()) +
          ggplot2::coord_fixed(ratio = 1) +
          tema_grafico(modo()) +
          ggplot2::labs(
            title = tr("Quarto de círculo", "Quarter circle"),
            subtitle = sprintf(
              com_cores(tr("{Destaque}: no círculo (4 × prop. = %s)", "{Destaque}: inside (4 × prop. = %s)"), modo()),
              fmt_num(s$est1, 4)
            ),
            x = expression(U[1]), y = expression(U[2]),
            caption = tr(
              "Morettin e Bussab, Prob. 5.49, 9.1 e Ex. 9.18",
              "Morettin and Bussab, Prob. 5.49, 9.1 and Ex. 9.18"
            )
          )
      } else {
        df_hist <- histograma_janela(d$estat_t, inf = -6, sup = 5, classes = 30L)
        grade_t <- seq(-6, 5, length.out = 300L)
        curva_t <- data.frame(t = grade_t, dens = stats::dt(grade_t, df = d$n_t - 1L))
        ggplot2::ggplot() +
          ggplot2::geom_rect(
            data = df_hist,
            ggplot2::aes(xmin = inf, xmax = sup, ymin = 0, ymax = densidade),
            fill = paleta_modo(modo())$destaque, alpha = 0.35, colour = p$fundo
          ) +
          ggplot2::geom_line(data = curva_t, ggplot2::aes(x = t, y = dens), colour = paleta_modo(modo())$referencia, linewidth = 1.05) +
          ggplot2::geom_vline(xintercept = c(-d$t_crit, d$t_crit), colour = p$linha, linetype = "dashed") +
          ggplot2::scale_x_continuous(limits = c(-6, 5), labels = rotulos_eixo()) +
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          tema_grafico(modo()) +
          ggplot2::labs(
            title = tr("Pivô T sob Exp(β) (n = 12)", "Pivot T under Exp(β) (n = 12)"),
            subtitle = sprintf(
              tr("Cauda esquerda escapa de ±%s", "Left tail escapes beyond ±%s"),
              fmt_num(d$t_crit, 2)
            ),
            x = "T", y = tr("Densidade", "Density"),
            caption = tr(
              "Agresti e Finlay, 5.3; Casella e Berger, Teo. 5.3.1",
              "Agresti and Finlay, 5.3; Casella and Berger, Thm. 5.3.1"
            )
          )
      }
    }, alt = shiny::reactive(tr(
      "Gráfico do mecanismo gerador da simulação de Monte Carlo selecionada",
      "Plot of the generating mechanism for the selected Monte Carlo simulation"
    )), bg = "transparent")

    output$grafico_convergencia <- shiny::renderPlot({
      s <- sim()
      p <- paleta_modo(modo())
      trj <- s$trajetorias
      env <- s$envelope
      trj_1 <- trj[trj$trajetoria == "1", ]
      trj_f <- trj[trj$trajetoria != "1", ]

      # Evita explosão visual do funil nos primeiros passos
      env_vis <- env[env$passo >= 15L, ]

      g <- ggplot2::ggplot() +
        ggplot2::geom_ribbon(
          data = env_vis,
          ggplot2::aes(x = passo, ymin = inf, ymax = sup),
          fill = paleta_modo(modo())$destaque, alpha = 0.13
        )

      if (nrow(trj_f) > 0L) {
        g <- g + ggplot2::geom_line(
          data = trj_f,
          ggplot2::aes(x = passo, y = estimativa, group = trajetoria),
          colour = p$secundario, alpha = 0.42, linewidth = 0.6
        )
      }

      if (identical(s$cenario, "cobertura_t")) {
        g <- g + ggplot2::geom_hline(yintercept = 0.95, colour = p$linha, linetype = "dotted", linewidth = 0.8)
      }

      g +
        ggplot2::geom_hline(yintercept = s$alvo, colour = paleta_modo(modo())$referencia, linetype = "dashed", linewidth = 0.95) +
        ggplot2::geom_line(
          data = trj_1,
          ggplot2::aes(x = passo, y = estimativa),
          colour = paleta_modo(modo())$destaque, linewidth = 1.05
        ) +
        ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
        ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
        tema_grafico(modo()) +
        ggplot2::labs(
          title = tr("Convergência na escala 1/√m", "Convergence at rate 1/√m"),
          subtitle = com_cores(tr(
            "Faixa {destaque_f}: funil de 95% (±1,96 · DP / √m)",
            "{Destaque} band: 95% funnel (±1.96 · SD / √m)"
          ), modo()),
          x = tr("Réplicas acumuladas (m)", "Cumulative replications (m)"),
          y = expression(hat(theta)[m]),
          caption = tr(
            "Casella e Berger, seções 5.5 e 5.6 (eq. 5.6.4)",
            "Casella and Berger, sections 5.5 and 5.6 (eq. 5.6.4)"
          )
        )
    }, alt = shiny::reactive(tr(
      "Trajetórias acumuladas da estimativa de Monte Carlo convergindo dentro do funil teórico na escala 1 sobre raiz de m",
      "Cumulative Monte Carlo estimate trajectories converging inside the theoretical 1 over square-root of m funnel"
    )))
  })
}
