# =============================================================================
# Script:  mod_alem_bootstrap.R (Menu "Para ir além": Método Delta vs.
#          bootstrap, bootstrap paramétrico e falha na fronteira de U(0, θ))
# Autor:  Thiago Meireles
# Atualizado: 2026-12-01
#
# Entrada:
#   - objetos e funções de _app_scripts/apps/simulacao-bootstrap/modulos/dados.R
# Saída:
#   - funções mod_alem_bootstrap_ui() e mod_alem_bootstrap_server()
# =============================================================================

texto_alem_bootstrap <- function() {
  tr(
    shiny::withMathJax(
      shiny::p(
        "O alcance e os limites do ", shiny::em("bootstrap"), " tornam-se evidentes quando aproximações analíticas de",
        "primeira ordem degeneram ou quando o estimador viola condições usuais de regularidade (Casella e Berger,",
        "seções 10.1.3, 10.1.4 e 10.6). Para estimar a variância \\(\\tau(p) = p(1 - p)\\) de uma Bernoulli pelo",
        "estimador de máxima verossimilhança \\(\\hat{p}(1 - \\hat{p})\\), o Método Delta de primeira ordem",
        "(eq. 10.1.7, Ex. 10.1.15) fornece \\(\\widehat{\\text{Var}}_{\\text{Delta},1} = \\hat{p}(1 - \\hat{p})(1 - 2\\hat{p})^2 / n\\).",
        "Como \\(\\tau'(p) = 1 - 2p\\) se anula em \\(p = 1/2\\), essa aproximação linear colapsa para \\(0\\) quando",
        "\\(\\hat{p} = 1/2\\), exigindo o Método Delta de segunda ordem,",
        "\\(\\widehat{\\text{Var}}_{\\text{Delta},2} = 2[\\hat{p}(1 - \\hat{p})/n]^2\\) (Teo. 5.5.26, usado no",
        "Ex. 10.1.21). O ", shiny::em("bootstrap"), " não paramétrico (Exs. 10.1.20 e 10.1.21), por sua vez, equivale",
        "a sortear \\(K^* \\sim \\text{Binomial}(n, \\hat{p})\\): na amostra em que \\(\\hat{p} = 1/2\\), ele evita o",
        "colapso sem cálculo de segundas derivadas, embora a esperança \\(E_p[\\text{Var}^*]\\) sobre amostras",
        "repetidas fique acima de \\(\\text{Var}_p\\) exatamente em \\(p = 1/2\\) porque flutuações de \\(\\hat{p}\\)",
        "deslocam o estimador para regiões onde \\(\\tau'(p) \\ne 0\\)."
      ),
      shiny::p(
        "Quando a família \\(f(x \\mid \\theta)\\) é bem especificada, o ", shiny::em("bootstrap"),
        " paramétrico substitui \\(\\hat{F}_n\\) pela distribuição ", shiny::em("plug-in"),
        " \\(f(x \\mid \\hat{\\theta})\\) (Casella e Berger, Exs. 5.6.6 e 10.1.22): nas \\(n = 9\\) observações",
        "normais do livro (\\(\\bar{x} = 2{,}71\\), \\(s^2 = 4{,}82\\), geradas com \\(\\sigma^2 = 4\\)), simular de",
        "\\(N(\\bar{x}, s^2)\\) aproxima melhor \\(\\text{Var}(S^2) = 4{,}00\\) do que substituir \\(s^2\\) em",
        "\\(2\\sigma^4 / 8 = 5{,}81\\), mas subestima severamente \\(\\text{Var}(S^2)\\) se a população tiver caudas",
        "pesadas como \\(t_5\\). Por fim, fora das condições de regularidade o ", shiny::em("bootstrap"),
        " não paramétrico pode falhar mesmo com \\(n\\) grande (Casella e Berger, seções 10.1.4, 10.6.2, 10.6.3 e",
        "10.6.5): em \\(X_1, \\dots, X_n \\sim U(0, \\theta)\\), o suporte depende de \\(\\theta\\) e o EMV",
        "\\(\\hat{\\theta} = X_{(n)}\\) situa-se na fronteira (Ex. 7.3.13; Morettin e Bussab, Probs. 10.39, 11.38 e",
        "11.42). Nesse contraexemplo clássico (Efron e Tibshirani, 1993, seção 7.4), toda reamostra satisfaz",
        "\\(X_{(n)}^* \\le X_{(n)}\\) e repete exatamente \\(X_{(n)}\\) com probabilidade",
        "\\(1 - (1 - 1/n)^n \\to 1 - e^{-1} \\approx 63{,}2\\%\\), impondo cobertura nula ao intervalo percentil."
      ),
      shiny::p(
        shiny::strong("Experimente:"),
        "no estudo Bernoulli, ajuste \\(y = n / 2\\) para ver o Método Delta de primeira ordem zerar enquanto o ",
        shiny::em("bootstrap"), " coincide com a variância binomial em \\(p = \\hat{p}\\), e compare no gráfico a",
        "curva média \\(E_p[\\text{Var}^*]\\) com \\(\\text{Var}_p\\); depois, selecione \\(U(0, \\theta)\\) para",
        "observar o átomo discreto de \\(63{,}2\\%\\) em \\(X_{(n)}\\)."
      )
    ),
    shiny::withMathJax(
      shiny::p(
        "Both the strengths and the limits of the bootstrap stand out when first-order analytical approximations",
        "degenerate or when an estimator violates standard regularity conditions (Casella and Berger, sections 10.1.3,",
        "10.1.4 and 10.6). For estimating the Bernoulli variance \\(\\tau(p) = p(1 - p)\\) via its MLE",
        "\\(\\hat{p}(1 - \\hat{p})\\), the first-order Delta Method (eq. 10.1.7, Ex. 10.1.15) yields",
        "\\(\\widehat{\\text{Var}}_{\\text{Delta},1} = \\hat{p}(1 - \\hat{p})(1 - 2\\hat{p})^2 / n\\). Because",
        "\\(\\tau'(p) = 1 - 2p\\) vanishes at \\(p = 1/2\\), that linear approximation collapses to \\(0\\) whenever",
        "\\(\\hat{p} = 1/2\\), requiring the second-order Delta Method,",
        "\\(\\widehat{\\text{Var}}_{\\text{Delta},2} = 2[\\hat{p}(1 - \\hat{p})/n]^2\\) (Thm. 5.5.26, used in",
        "Ex. 10.1.21). The nonparametric bootstrap (Exs. 10.1.20 and 10.1.21), in turn, is equivalent to drawing",
        "\\(K^* \\sim \\text{Binomial}(n, \\hat{p})\\): on a sample with \\(\\hat{p} = 1/2\\), it avoids the collapse",
        "without computing second derivatives, although its unconditional expectation \\(E_p[\\text{Var}^*]\\) across",
        "repeated samples sits above \\(\\text{Var}_p\\) right at \\(p = 1/2\\) because fluctuations in \\(\\hat{p}\\)",
        "push the plug-in distribution into regions where \\(\\tau'(p) \\ne 0\\)."
      ),
      shiny::p(
        "When a parametric family \\(f(x \\mid \\theta)\\) is well specified, the parametric bootstrap replaces",
        "\\(\\hat{F}_n\\) with the plug-in model \\(f(x \\mid \\hat{\\theta})\\) (Casella and Berger, Exs. 5.6.6 and",
        "10.1.22): on the textbook's \\(n = 9\\) normal observations (\\(\\bar{x} = 2.71\\), \\(s^2 = 4.82\\), drawn",
        "with \\(\\sigma^2 = 4\\)), simulating from \\(N(\\bar{x}, s^2)\\) gets closer to the true",
        "\\(\\text{Var}(S^2) = 4.00\\) than plugging \\(s^2\\) into \\(2\\sigma^4 / 8 = 5.81\\), yet severely",
        "understates \\(\\text{Var}(S^2)\\) when the true population has heavy tails such as \\(t_5\\). Finally,",
        "outside regularity conditions the nonparametric bootstrap can fail even for large \\(n\\) (Casella and Berger,",
        "sections 10.1.4, 10.6.2, 10.6.3 and 10.6.5): under \\(X_1, \\dots, X_n \\sim U(0, \\theta)\\), the support",
        "depends on \\(\\theta\\) and the MLE \\(\\hat{\\theta} = X_{(n)}\\) lies on the boundary (Ex. 7.3.13;",
        "Morettin and Bussab, Probs. 10.39, 11.38 and 11.42). In this classic counterexample (Efron and Tibshirani,",
        "1993, section 7.4), every resample satisfies \\(X_{(n)}^* \\le X_{(n)}\\) and hits \\(X_{(n)}\\) with",
        "probability \\(1 - (1 - 1/n)^n \\to 1 - e^{-1} \\approx 63.2\\%\\), giving the percentile interval zero coverage."
      ),
      shiny::p(
        shiny::strong("Try it:"),
        "in the Bernoulli study, set \\(y = n / 2\\) to see first-order Delta hit zero while the bootstrap matches the",
        "exact binomial variance at \\(p = \\hat{p}\\), and compare the unconditional curve \\(E_p[\\text{Var}^*]\\)",
        "against \\(\\text{Var}_p\\); then select \\(U(0, \\theta)\\) to inspect the \\(63.2\\%\\) discrete atom at",
        "\\(X_{(n)}\\)."
      )
    )
  )
}

cuidados_alem_bootstrap <- function() {
  tr(
    c(
      "Nota sobre a Tabela 10.1.1 de Casella e Berger" = paste(
        "com n = 24, a variância binomial exata de p̂(1 − p̂) em p = 1/4, 1/2 e 2/3 vale 0,00191, 0,00021 e 0,00111;",
        "no Ex. 10.1.21, a linha do Método Delta já usa a 2.ª ordem (0,00022) em p̂ = 1/2, enquanto os valores ~0,005",
        "impressos para Bootstrap e Verdadeira decorrem de errata numérica conhecida no script original do livro."
      ),
      "Paramétrico troca risco de modelo por suavidade" = paste(
        "em amostras pequenas como n = 9, simular de N(x̄, s²) evita a discretização de F̂_n, porém impõe curtose em",
        "excesso nula: sob caudas pesadas (t com 5 gl), subestima Var(S²) tanto quanto a fórmula normal."
      ),
      "Fronteira do suporte e dependência invalidam o bootstrap ingênuo" = paste(
        "estatísticas governadas por extremos amostrais (como X_(n) em U(0, θ); Efron e Tibshirani, 1993, seção 7.4)",
        "ou dados dependentes reamostrados como iid violam a consistência do bootstrap padrão (Casella e Berger, seções 10.6.3 e 10.6.5)."
      )
    ),
    c(
      "Note on Casella and Berger's Table 10.1.1" = paste(
        "at n = 24, the exact binomial variance of p̂(1 − p̂) for p = 1/4, 1/2 and 2/3 is 0.00191, 0.00021 and 0.00111;",
        "in Ex. 10.1.21, the Delta Method row already switches to 2nd order (0.00022) at p̂ = 1/2, whereas the ~0.005",
        "entries printed for Bootstrap and True stem from a known numerical erratum in the book's original script."
      ),
      "Parametric bootstrap trades model risk for smoothness" = paste(
        "for small n such as n = 9, simulating from N(x̄, s²) avoids the discreteness of F̂_n, yet imposes zero",
        "excess kurtosis: under heavy tails (t with 5 df), it understates Var(S²) just like the normal formula."
      ),
      "Support boundaries and dependence break naive bootstrap" = paste(
        "statistics governed by sample extremes (such as X_(n) in U(0, θ); Efron and Tibshirani, 1993, section 7.4)",
        "or dependent observations resampled as if iid violate standard bootstrap consistency (Casella and Berger, sections 10.6.3 and 10.6.5)."
      )
    )
  )
}

mod_alem_bootstrap_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 320,
      shiny::selectInput(
        ns("estudo"), tr("Estudo de caso (Casella e Berger, cap. 10)", "Case study (Casella and Berger, ch. 10)"),
        choices = stats::setNames(
          c("delta", "parametrico", "uniforme"),
          c(
            tr("1. Bootstrap vs. Método Delta em p̂(1 − p̂)", "1. Bootstrap vs. Delta Method for p̂(1 − p̂)"),
            tr("2. Paramétrico vs. não paramétrico para S²", "2. Parametric vs. nonparametric for S²"),
            tr("3. Falha na fronteira: X_(n) em U(0, θ)", "3. Boundary failure: X_(n) in U(0, θ)")
          )
        )
      ),
      shiny::uiOutput(ns("controles_estudo")),
      shiny::hr(),
      shiny::sliderInput(
        ns("b_rep"), tr("Réplicas bootstrap (B)", "Bootstrap replications (B)"),
        min = 300, max = 3000, value = 1000, step = 100, sep = sep_milhar()
      ),
      shiny::actionButton(
        ns("simular"), tr("Executar simulação", "Run simulation"),
        class = "btn-primary", icon = shiny::icon("bolt")
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(full_screen = TRUE, bslib::card_body(shiny::plotOutput(ns("grafico_alem"), height = "410px"))),
      bslib::card(
        bslib::card_header(tr("Síntese numérica do estudo", "Numerical summary of the study")),
        bslib::card_body(
          shiny::uiOutput(ns("tabela_alem")),
          shiny::hr(),
          shiny::uiOutput(ns("leitura_alem"))
        )
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(bslib::card_header(rotulo_entenda()), bslib::card_body(texto_alem_bootstrap())),
      cartao_cuidados(tr("Cuidados", "Watch out"), cuidados_alem_bootstrap())
    )
  )
}

mod_alem_bootstrap_server <- function(id, modo = shiny::reactive("light")) {
  shiny::moduleServer(id, function(input, output, session) {

    output$controles_estudo <- shiny::renderUI({
      shiny::req(input$estudo)
      if (identical(input$estudo, "delta")) {
        n_atu <- shiny::isolate(input$n_bern) %||% 24L
        y_atu <- min(shiny::isolate(input$y_bern) %||% 12L, n_atu)
        shiny::tagList(
          shiny::sliderInput(
            session$ns("n_bern"), tr("Tamanho da amostra Bernoulli (n)", "Bernoulli sample size (n)"),
            min = 12, max = 60, value = n_atu, step = 4
          ),
          shiny::sliderInput(
            session$ns("y_bern"), tr("Sucessos observados (y, logo p̂ = y/n)", "Observed successes (y, so p̂ = y/n)"),
            min = 0, max = n_atu, value = y_atu, step = 1
          )
        )
      } else if (identical(input$estudo, "parametrico")) {
        shiny::tagList(
          shiny::selectInput(
            session$ns("fonte_s2"), tr("Origem da amostra (σ² verdadeiro = 4)", "Sample source (true σ² = 4)"),
            choices = stats::setNames(
              c("cb1022", "normal", "t5"),
              c(
                tr("Dados fixos do Ex. 10.1.22 (n = 9, Normal)", "Fixed Ex. 10.1.22 data (n = 9, Normal)"),
                tr("Nova amostra Normal N(3, 4)", "Fresh Normal sample N(3, 4)"),
                tr("Nova amostra de cauda pesada t(5) (Var = 4)", "Fresh heavy-tailed t(5) sample (Var = 4)")
              )
            ),
            selected = shiny::isolate(input$fonte_s2) %||% "cb1022"
          ),
          shiny::uiOutput(session$ns("controle_n_s2"))
        )
      } else {
        shiny::tagList(
          shiny::sliderInput(
            session$ns("theta_unif"), tr("Limite superior verdadeiro θ de U(0, θ)", "True upper bound θ of U(0, θ)"),
            min = 5, max = 20, value = shiny::isolate(input$theta_unif) %||% 10, step = 1
          ),
          shiny::sliderInput(
            session$ns("n_unif"), tr("Tamanho da amostra (n)", "Sample size (n)"),
            min = 8, max = 60, value = shiny::isolate(input$n_unif) %||% 25, step = 1
          )
        )
      }
    })

    output$controle_n_s2 <- shiny::renderUI({
      f_v <- input$fonte_s2 %||% "cb1022"
      if (identical(f_v, "cb1022")) {
        return(shiny::helpText(tr(
          "Amostra fixa do Ex. 10.1.22 (n = 9, x̄ = 2,71 e s² = 4,82).",
          "Fixed Ex. 10.1.22 sample (n = 9, x̄ = 2.71 and s² = 4.82)."
        )))
      }
      shiny::sliderInput(
        session$ns("n_s2"), tr("Tamanho n da amostra sorteada", "Sample size n of fresh draw"),
        min = 9, max = 50, value = shiny::isolate(input$n_s2) %||% 15, step = 1
      )
    })

    shiny::observeEvent(input$n_bern, {
      shiny::req(is.finite(input$n_bern))
      n_b <- as.integer(input$n_bern)
      y_ant <- if (!is.null(input$y_bern) && is.finite(input$y_bern)) as.integer(input$y_bern) else n_b %/% 2L
      y_b <- min(y_ant, n_b)
      if (!identical(y_b, y_ant)) shiny::freezeReactiveValue(input, "y_bern")
      shiny::updateSliderInput(session, "y_bern", max = n_b, value = y_b)
    }, ignoreInit = TRUE)

    b_rep_deb <- shiny::reactive({
      shiny::req(is.finite(input$b_rep))
      as.integer(input$b_rep)
    }) |> shiny::debounce(250)

    params_delta <- shiny::reactive({
      n_v <- if (!is.null(input$n_bern) && is.finite(input$n_bern)) as.integer(input$n_bern) else 24L
      y_v <- if (!is.null(input$y_bern) && is.finite(input$y_bern)) min(as.integer(input$y_bern), n_v) else 12L
      list(n = n_v, y = y_v)
    }) |> shiny::debounce(250)

    n_s2_deb <- shiny::reactive({
      if (!is.null(input$n_s2) && is.finite(input$n_s2)) as.integer(input$n_s2) else 15L
    }) |> shiny::debounce(250)

    amostra_s2 <- shiny::reactive({
      input$simular
      f_v <- input$fonte_s2 %||% "cb1022"
      if (identical(f_v, "cb1022")) return(list(fonte = f_v, x = ex_cb_1022))
      list(fonte = f_v, x = sortear_amostra_s2(fonte = f_v, n = n_s2_deb()))
    })

    params_unif <- shiny::reactive({
      th_v <- if (!is.null(input$theta_unif) && is.finite(input$theta_unif)) input$theta_unif else 10
      n_v <- if (!is.null(input$n_unif) && is.finite(input$n_unif)) as.integer(input$n_unif) else 25L
      list(theta = th_v, n = n_v)
    }) |> shiny::debounce(250)

    amostra_unif <- shiny::reactive({
      input$simular
      pu <- params_unif()
      list(theta = pu$theta, n = pu$n, x = stats::runif(pu$n, min = 0, max = pu$theta))
    })

    res_alem <- shiny::reactive({
      input$simular
      shiny::req(input$estudo)
      b_v <- b_rep_deb()

      if (identical(input$estudo, "delta")) {
        pd <- params_delta()
        list(tipo = "delta", dados = simular_delta_boot_bernoulli(n = pd$n, p_obs_sucessos = pd$y, b_rep = b_v))
      } else if (identical(input$estudo, "parametrico")) {
        am <- amostra_s2()
        list(
          tipo = "parametrico",
          dados = simular_boot_parametrico_s2(fonte = am$fonte, n = length(am$x), b_rep = b_v, x_amostra = am$x)
        )
      } else {
        au <- amostra_unif()
        list(
          tipo = "uniforme",
          dados = simular_falha_uniforme(n = au$n, theta = au$theta, b_rep = b_v, x_amostra = au$x)
        )
      }
    })

    output$grafico_alem <- shiny::renderPlot({
      r <- res_alem()
      d <- r$dados
      p <- paleta_modo(modo())

      if (identical(r$tipo, "delta")) {
        cv <- d$curva
        rot_v <- tr("Verdadeira Var_p", "True Var_p")
        rot_b <- tr("E_p[Var* bootstrap]", "E_p[Bootstrap Var*]")
        rot_d <- tr("Delta 1.ª ordem", "1st-order Delta")

        df_lin <- data.frame(
          pr = rep(cv$p, 3L),
          var = c(cv$verdadeira, cv$boot_esperada, cv$delta1),
          metodo = factor(
            c(rep(rot_v, nrow(cv)), rep(rot_b, nrow(cv)), rep(rot_d, nrow(cv))),
            levels = c(rot_v, rot_b, rot_d)
          )
        )
        df_pts <- data.frame(
          pr = c(d$phat, d$phat),
          var = c(d$var_boot, d$var_delta1),
          metodo = factor(c(rot_b, rot_d), levels = c(rot_v, rot_b, rot_d))
        )

        ggplot2::ggplot(df_lin, ggplot2::aes(x = pr, y = var, colour = metodo, linetype = metodo)) +
          ggplot2::geom_line(linewidth = 1.05) +
          ggplot2::geom_vline(xintercept = d$phat, colour = p$secundario, linetype = "dotted") +
          ggplot2::geom_point(data = df_pts, size = 3.2) +
          ggplot2::scale_colour_manual(values = c(p$linha, cores_app$destaque, cores_app$referencia)) +
          ggplot2::scale_linetype_manual(values = c("solid", "dashed", "twodash")) +
          ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          tema_grafico(modo()) +
          ggplot2::theme(legend.position = "top") +
          ggplot2::labs(
            title = sprintf(
              tr("Variância do estimador de p(1 − p) ao longo de p (n = %d)", "Variance of the p(1 − p) estimator across p (n = %d)"),
              d$n
            ),
            subtitle = sprintf(
              tr("Pontos na proporção observada = %s: Delta de 1.ª ordem zera em 0,50", "Points at observed proportion = %s: 1st-order Delta hits zero at 0.50"),
              fmt_num(d$phat, 2)
            ),
            x = "p", y = expression(Var(hat(p)(1 - hat(p)))), colour = NULL, linetype = NULL,
            caption = tr(
              "Casella e Berger, Teo. 5.5.26 e Exs. 10.1.15, 10.1.20 e 10.1.21",
              "Casella and Berger, Thm. 5.5.26 and Exs. 10.1.15, 10.1.20 and 10.1.21"
            )
          )
      } else if (identical(r$tipo, "parametrico")) {
        rot_par <- tr("Paramétrico normal", "Normal parametric")
        rot_np  <- tr("Não paramétrico empírico", "Empirical nonparametric")
        df_s2 <- data.frame(
          s2 = c(d$s2_param, d$s2_np),
          metodo = factor(
            c(rep(rot_par, length(d$s2_param)), rep(rot_np, length(d$s2_np))),
            levels = c(rot_par, rot_np)
          )
        )
        ggplot2::ggplot(df_s2, ggplot2::aes(x = s2, fill = metodo, colour = metodo)) +
          ggplot2::geom_density(alpha = 0.28, linewidth = 0.95) +
          ggplot2::geom_vline(xintercept = d$s2, colour = p$linha, linewidth = 0.95) +
          ggplot2::geom_vline(xintercept = 4, colour = cores_app$referencia, linetype = "dashed", linewidth = 0.95) +
          ggplot2::scale_fill_manual(values = c(cores_app$destaque, p$neutro)) +
          ggplot2::scale_colour_manual(values = c(cores_app$destaque, p$secundario)) +
          ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          tema_grafico(modo()) +
          ggplot2::theme(legend.position = "top") +
          ggplot2::labs(
            title = sprintf(tr("Distribuições bootstrap da variância amostral (n = %d)", "Bootstrap distributions of sample variance (n = %d)"), d$n),
            subtitle = tr("Traço contínuo: s² da amostra | Tracejado vermelho: σ² = 4 verdadeiro", "Solid line: sample s² | Dashed red: true σ² = 4"),
            x = expression(S^"2*"), y = tr("Densidade", "Density"), fill = NULL, colour = NULL,
            caption = tr("Casella e Berger, Exs. 5.6.6 e 10.1.22", "Casella and Berger, Exs. 5.6.6 and 10.1.22")
          )
      } else {
        rot_np   <- tr("Bootstrap não paramétrico X*_(n)", "Nonparametric bootstrap X*_(n)")
        rot_real <- tr("População real X_(n) ~ U(0, θ)", "True population X_(n) ~ U(0, θ)")
        df_u <- data.frame(
          maximo = c(d$max_np, d$max_real),
          origem = factor(
            c(rep(rot_np, length(d$max_np)), rep(rot_real, length(d$max_real))),
            levels = c(rot_np, rot_real)
          )
        )
        ggplot2::ggplot(df_u, ggplot2::aes(x = maximo, fill = origem)) +
          ggplot2::geom_histogram(
            ggplot2::aes(y = ggplot2::after_stat(density)),
            position = "identity", bins = 35, alpha = 0.45, colour = p$fundo
          ) +
          ggplot2::geom_vline(xintercept = d$x_max, colour = cores_app$destaque, linewidth = 1.05) +
          ggplot2::geom_vline(xintercept = d$theta, colour = cores_app$referencia, linetype = "dashed", linewidth = 1.05) +
          ggplot2::scale_fill_manual(values = c(cores_app$destaque, cores_app$referencia)) +
          ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          tema_grafico(modo()) +
          ggplot2::theme(legend.position = "top") +
          ggplot2::labs(
            title = tr("Átomo discreto de X*_(n) vs. distribuição real de X_(n)", "Discrete atom of X*_(n) vs. true distribution of X_(n)"),
            subtitle = sprintf(
              tr("Átomo em X_(n) = %s concentra %s das reamostras; nenhuma alcança θ = %s", "Atom at X_(n) = %s holds %s of resamples; none reaches θ = %s"),
              fmt_num(d$x_max, 2), fmt_pct(d$massa_atomo_emp, 1), fmt_num(d$theta, 1)
            ),
            x = tr("Máximo amostral", "Sample maximum"),
            y = tr("Densidade", "Density"), fill = NULL,
            caption = tr(
              "Casella e Berger, Ex. 7.3.13 e seção 10.6; Efron e Tibshirani (1993, seção 7.4)",
              "Casella and Berger, Ex. 7.3.13 and section 10.6; Efron and Tibshirani (1993, section 7.4)"
            )
          )
      }
    }, alt = shiny::reactive(tr(
      "Gráfico comparativo do estudo de caso avançado sobre Método Delta, bootstrap paramétrico ou falha na fronteira uniforme",
      "Comparative plot for the advanced case study on the Delta Method, parametric bootstrap or uniform boundary failure"
    )))

    output$tabela_alem <- shiny::renderUI({
      r <- res_alem()
      d <- r$dados

      if (identical(r$tipo, "delta")) {
        df <- data.frame(
          Metodo = c(
            tr("Variância verdadeira em p = p̂ (igual a Var* exata)", "True variance at p = p̂ (equals exact Var*)"),
            tr("Bootstrap não paramétrico Var*_B", "Nonparametric bootstrap Var*_B"),
            tr("Método Delta de 1.ª ordem", "1st-order Delta Method"),
            tr("Método Delta de 2.ª ordem (Teo. 5.5.26)", "2nd-order Delta Method (Thm. 5.5.26)")
          ),
          Var = c(
            fmt_num(d$var_verdadeira, 5),
            fmt_num(d$var_boot, 5),
            fmt_num(d$var_delta1, 5),
            fmt_num(d$var_delta2, 5)
          ),
          EP = c(
            fmt_num(sqrt(d$var_verdadeira), 4),
            fmt_num(sqrt(d$var_boot), 4),
            fmt_num(sqrt(d$var_delta1), 4),
            fmt_num(sqrt(d$var_delta2), 4)
          ),
          stringsAsFactors = FALSE
        )
        names(df) <- c(tr("Avaliação", "Evaluation"), tr("Variância", "Variance"), tr("Erro padrão", "Std. error"))
        return(tabela_html(df, c("", "num", "num")))
      }

      if (identical(r$tipo, "parametrico")) {
        df <- data.frame(
          Metodo = c(
            tr("Verdadeira Var(S²) na população", "True population Var(S²)"),
            tr("Bootstrap paramétrico N(x̄, s²)", "Parametric bootstrap N(x̄, s²)"),
            tr("Bootstrap não paramétrico F̂_n", "Nonparametric bootstrap F̂_n"),
            tr("Fórmula normal plug-in 2(s²)²/(n−1)", "Normal plug-in 2(s²)²/(n−1)")
          ),
          Valor = c(
            fmt_num(d$var_real_s2, 2),
            fmt_num(d$var_param, 2),
            fmt_num(d$var_np, 2),
            fmt_num(d$var_formula_normal, 2)
          ),
          stringsAsFactors = FALSE
        )
        names(df) <- c(tr("Estimador de Var(S²)", "Estimator of Var(S²)"), tr("Valor", "Value"))
        return(tabela_html(df, c("", "num")))
      }

      df <- data.frame(
        Item = c(
          tr("Parâmetro verdadeiro θ", "True parameter θ"),
          tr("Máximo observado X_(n)", "Observed maximum X_(n)"),
          tr("Massa em X*_(n) = X_(n) (emp. / teór.)", "Mass at X*_(n) = X_(n) (emp. / theor.)"),
          tr("IC 95% percentil não paramétrico", "Nonparametric 95% percentile CI"),
          tr("EP real vs. EP*_NP vs. EP*_Param", "True SE vs. NP SE* vs. Param SE*")
        ),
        Valor = c(
          fmt_num(d$theta, 2),
          fmt_num(d$x_max, 3),
          sprintf("%s / %s", fmt_pct(d$massa_atomo_emp, 1), fmt_pct(d$massa_atomo_teo, 1)),
          fmt_intervalo(d$ic_perc_np[1], d$ic_perc_np[2], 2),
          sprintf("%s | %s | %s", fmt_num(d$ep_real, 3), fmt_num(d$ep_np, 3), fmt_num(d$ep_param, 3))
        ),
        stringsAsFactors = FALSE
      )
      names(df) <- c(tr("Quantidade", "Quantity"), tr("Resultado", "Result"))
      tabela_html(df, c("", "num"))
    })

    output$leitura_alem <- shiny::renderUI({
      r <- res_alem()
      d <- r$dados
      if (identical(r$tipo, "delta")) {
        if (abs(d$phat - 0.5) < 1e-9) {
          return(shiny::p(class = "mb-0", sprintf(
            tr(
              "Exatamente em p̂ = 0,50, a derivada 1 − 2p̂ se anula e o Método Delta de 1.ª ordem zera, enquanto o de 2.ª ordem dá %s e o bootstrap estima %s (binomial exata em p = 0,50: %s; média E_{0,5}[Var*] sobre amostras: %s).",
              "Right at p̂ = 0.50, the derivative 1 − 2p̂ vanishes and 1st-order Delta hits zero, whereas 2nd-order Delta gives %s and the bootstrap estimates %s (exact binomial at p = 0.50: %s; unconditional E_{0.5}[Var*] across samples: %s)."
            ),
            fmt_num(d$var_delta2, 5), fmt_num(d$var_boot, 5), fmt_num(d$var_verdadeira, 5),
            fmt_num(d$curva$boot_esperada[which.min(abs(d$curva$p - 0.5))], 5)
          )))
        }
        return(shiny::p(class = "mb-0", sprintf(
          tr(
            "Em p̂ = %s (τ̂ = %s), o bootstrap entrega Var*_B = %s frente a %s da variância exata em p = p̂ e %s do Método Delta de 1.ª ordem.",
            "At p̂ = %s (τ̂ = %s), the bootstrap yields Var*_B = %s against %s for the exact variance at p = p̂ and %s from 1st-order Delta."
          ),
          fmt_num(d$phat, 2), fmt_num(d$tau_hat, 3), fmt_num(d$var_boot, 5),
          fmt_num(d$var_verdadeira, 5), fmt_num(d$var_delta1, 5)
        )))
      }
      if (identical(r$tipo, "parametrico")) {
        if (identical(d$fonte, "t5")) {
          return(shiny::p(class = "mb-0", tr(
            "Sob caudas pesadas t(5), Var(S²) verdadeira cresce com o quarto momento central, mas tanto o bootstrap paramétrico normal quanto 2(s²)²/(n−1) fixam curtose normal e subestimam a dispersão.",
            "Under heavy-tailed t(5) draws, true Var(S²) is inflated by the fourth central moment, yet both normal parametric bootstrap and 2(s²)²/(n−1) enforce zero excess kurtosis and understate variance."
          )))
        }
        return(shiny::p(class = "mb-0", sprintf(
          tr(
            "Na amostra atual (x̄ = %s, s² = %s), o bootstrap paramétrico N(x̄, s²) estima Var*_B(S²) = %s frente à variância populacional %s.",
            "In the current sample (x̄ = %s, s² = %s), normal parametric bootstrap estimates Var*_B(S²) = %s against population variance %s."
          ),
          fmt_num(d$xbar, 2), fmt_num(d$s2, 2), fmt_num(d$var_param, 2), fmt_num(d$var_real_s2, 2)
        )))
      }
      shiny::p(class = "mb-0", sprintf(
        tr(
          "Como X_(n) = %s é estritamente menor que θ = %s, o intervalo percentil %s termina em X_(n) e deixa de cobrir θ em 100%% das amostras contínuas.",
          "Because X_(n) = %s is strictly below θ = %s, the percentile interval %s stops at X_(n) and misses θ in 100%% of continuous samples."
        ),
        fmt_num(d$x_max, 3), fmt_num(d$theta, 2), fmt_intervalo(d$ic_perc_np[1], d$ic_perc_np[2], 2)
      ))
    })
  })
}
