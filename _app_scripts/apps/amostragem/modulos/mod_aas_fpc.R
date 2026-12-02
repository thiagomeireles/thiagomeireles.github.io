# =============================================================================
# Script:  mod_aas_fpc.R (Aba 1: AAS com vs. sem reposição)
# Autor:  Thiago Meireles
# Atualizado: 2026-11-30
#
# Entrada:
#   - Modo populacional (população exata {1, 3, 5, 5, 7} do livro ou população
#     finita geral N), tamanho da amostra n e botão de novo sorteio
# Saída:
#   - Distribuição amostral de X̄ com/sem reposição, tabela do fator de correção
#     para população finita (FPC) e notas conceituais
# =============================================================================

mod_aas_fpc_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 330,
      shiny::selectInput(
        ns("modo_pop"),
        tr("População analisada", "Target population"),
        choices = stats::setNames(
          c("livro", "finita"),
          c(
            tr(
              "Exata do livro: {1, 3, 5, 5, 7} (N = 5)",
              "Exact textbook set: {1, 3, 5, 5, 7} (N = 5)"
            ),
            tr(
              "População finita geral (N de 30 a 300)",
              "General finite population (N from 30 to 300)"
            )
          )
        ),
        selected = "finita"
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] === 'livro'", ns("modo_pop")),
        shiny::sliderInput(
          ns("n_livro"),
          tr("Tamanho da amostra n", "Sample size n"),
          min = 2, max = 5, value = 2, step = 1
        ),
        shiny::p(
          class = "small text-muted mb-0",
          tr(
            "Enumeração exata de todas as N^n amostras com reposição e de todas as amostras sem reposição (Morettin e Bussab, Exs. 10.7, 10.9, 10.10 e Problema 10.36).",
            "Exact enumeration of all N^n samples with replacement and all samples without replacement (Morettin & Bussab, Exs. 10.7, 10.9, 10.10, and Problem 10.36)."
          )
        )
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] === 'finita'", ns("modo_pop")),
        shiny::sliderInput(
          ns("pop_n"),
          tr("Tamanho da população N", "Population size N"),
          min = 30, max = 300, value = 80, step = 10, sep = sep_milhar()
        ),
        shiny::sliderInput(
          ns("n_am"),
          tr("Tamanho da amostra n", "Sample size n"),
          min = 5, max = 80, value = 25, step = 5, sep = sep_milhar()
        ),
        shiny::actionButton(
          ns("sortear"),
          tr("Sortear 500 amostras", "Draw 500 samples"),
          class = "btn-sm btn-primary mt-1"
        )
      )
    ),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header(tr(
          "Distribuição amostral de X̄: com vs. sem reposição",
          "Sampling distribution of X̄: with vs. without replacement"
        )),
        bslib::card_body(shiny::plotOutput(ns("grafico_fpc"), height = "350px"))
      ),
      bslib::card(
        bslib::card_header(tr(
          "Fator de correção para população finita (FPC)",
          "Finite population correction factor (FPC)"
        )),
        bslib::card_body(
          shiny::uiOutput(ns("tabela_fpc")),
          shiny::hr(),
          shiny::uiOutput(ns("resumo_fpc"))
        )
      )
    ),
    bslib::layout_columns(
      col_widths = c(6, 6),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(
          shiny::p(tr(
            "Na amostragem aleatória simples com reposição, cada sorteio recompõe a população inteira; por isso, X₁, …, Xₙ são independentes e identicamente distribuídas (i.i.d.), com E(X̄) = μ e Var(X̄) = σ²/n (Morettin e Bussab, seções 10.5 e 10.8, Teorema 10.1; Casella e Berger, Definição 5.1.1 e Teorema 5.2.6). Na prática de pesquisa, no entanto, ninguém entrevista a mesma pessoa duas vezes: sorteia-se sem reposição.",
            "Under simple random sampling with replacement, each draw restores the full population; therefore, X₁, …, Xₙ are independent and identically distributed (i.i.d.), with E(X̄) = μ and Var(X̄) = σ²/n (Morettin & Bussab, sections 10.5 and 10.8, Theorem 10.1; Casella & Berger, Definition 5.1.1 and Theorem 5.2.6). In survey practice, however, we do not interview the same unit twice: we sample without replacement."
          )),
          shiny::p(tr(
            "Sem reposição, cada Xᵢ continua tendo a mesma distribuição marginal: cada uma das N unidades tem probabilidade 1/N de ocupar a posição i (Casella e Berger, seção 5.1, eq. 5.1.3). Os sorteios, porém, deixam de ser independentes: sair um valor alto reduz a probabilidade de outro valor alto. A covariância entre dois sorteios é Cov(Xᵢ, Xⱼ) = −σ²/(N − 1), com σ² de divisor N, o que se deduz de Var(X₁ + ⋯ + X_N) = 0 quando n = N. Essa dependência multiplica a variância de X̄ pelo fator (N − n)/(N − 1) (Morettin e Bussab, Problema 10.36; o mesmo fator aparece na variância da hipergeométrica, cap. 6, seção 6.6.4, eq. 6.21).",
            "Without replacement, each Xᵢ still has the same marginal distribution: each of the N units has probability 1/N of being the i-th draw (Casella & Berger, section 5.1, eq. 5.1.3). The draws, however, are no longer independent: drawing a large value lowers the probability of another large value. The covariance between two draws is Cov(Xᵢ, Xⱼ) = −σ²/(N − 1), with σ² using divisor N, which follows from Var(X₁ + ⋯ + X_N) = 0 when n = N. This dependence multiplies Var(X̄) by the factor (N − n)/(N − 1) (Morettin & Bussab, Problem 10.36; the same factor appears in the hypergeometric variance, ch. 6, section 6.6.4, eq. 6.21)."
          )),
          shiny::p(
            class = "mb-0",
            shiny::strong(tr("Experimente:", "Try this:")),
            tr(
              " mude para a população exata {1, 3, 5, 5, 7} com n = 2. Confira μ = 4,2, σ² = 4,16, Var(X̄) = 2,08 com reposição (Ex. 10.10) e Var(X̄) = 2,08 × (3/4) = 1,56 sem reposição (Problema 10.36): extremos como X̄ = 1 e X̄ = 7 somem porque (1, 1) e (7, 7) não podem ocorrer. Depois leve n até 5 (censo) e veja Var(X̄) cair a zero.",
              " switch to the exact set {1, 3, 5, 5, 7} with n = 2. Check μ = 4.2, σ² = 4.16, Var(X̄) = 2.08 with replacement (Ex. 10.10), and Var(X̄) = 2.08 × (3/4) = 1.56 without replacement (Problem 10.36): extremes such as X̄ = 1 and X̄ = 7 vanish because (1, 1) and (7, 7) cannot occur. Then move n up to 5 (census) and watch Var(X̄) drop to zero."
            )
          )
        )
      ),
      cartao_cuidados(
        tr("Cuidados", "Watch out"),
        stats::setNames(
          list(
            tr(
              "sem reposição, X₁, …, Xₙ são identicamente distribuídas, mas não independentes. Quando N é grande em relação a n, elas são quase independentes (Casella e Berger, seção 5.1), e o fator (N − n)/(N − 1) fica perto de 1 (Morettin e Bussab, Problema 10.36); uma regra prática usual é ignorar a correção quando n/N ≤ 5%. No Ex. 5.1.3 de Casella e Berger (N = 1.000, n = 10), a probabilidade de os dez valores sorteados serem todos maiores que 200 é 0,1074 supondo independência e 0,1062 exata, pela hipergeométrica.",
              "without replacement, X₁, …, Xₙ are identically distributed, but not independent. When N is large relative to n, they are nearly independent (Casella & Berger, section 5.1), and the factor (N − n)/(N − 1) is close to 1 (Morettin & Bussab, Problem 10.36); a common rule of thumb ignores the correction when n/N ≤ 5%. In Casella & Berger Ex. 5.1.3 (N = 1,000, n = 10), the probability that all ten sampled values exceed 200 is 0.1074 assuming independence and 0.1062 exactly, from the hypergeometric."
            ),
            tr(
              "o que governa a precisão de X̄ em populações grandes é o tamanho absoluto n, e não a fração n/N sozinha (Agresti e Finlay, seção 5.4, p. 124). Uma amostra de n = 1.000 tem praticamente o mesmo erro padrão em uma cidade de 50 mil habitantes ou em um país de 200 milhões.",
              "what governs the precision of X̄ in large populations is the absolute size n, not the fraction n/N on its own (Agresti & Finlay, section 5.4, p. 124). A sample of n = 1,000 has nearly the same standard error in a city of 50,000 residents as in a country of 200 million."
            ),
            tr(
              "atenção ao divisor da variância populacional: Morettin e Bussab definem σ² com divisor N (Ex. 10.10; Problema 10.42), o que leva a Var(X̄) = (σ²/n)(N − n)/(N − 1) (Problema 10.36). Textos de amostragem (Bolfarine e Bussab, cap. 3; Lohr, cap. 2) usam S² com divisor N − 1, que absorve N/(N − 1) e escreve a mesma quantidade como (1/n − 1/N)S². O análogo bayesiano é a eq. 8.6 de Gelman et al. (seção 8.3): ȳ | y_obs ≈ N(ȳ_obs, (1/n − 1/N)s²_obs).",
              "mind the population variance denominator: Morettin & Bussab define σ² with divisor N (Ex. 10.10; Problem 10.42), yielding Var(X̄) = (σ²/n)(N − n)/(N − 1) (Problem 10.36). Survey texts (Bolfarine & Bussab, ch. 3; Lohr, ch. 2) use S² with divisor N − 1, which absorbs N/(N − 1) and writes the same quantity as (1/n − 1/N)S². The Bayesian analogue is Gelman et al. eq. 8.6 (section 8.3): ȳ | y_obs ≈ N(ȳ_obs, (1/n − 1/N)s²_obs)."
            )
          ),
          c(
            tr("Idênticas não significa independentes", "Identical does not mean independent"),
            tr("Importa n, não n/N em N grande", "Absolute n drives precision for large N"),
            tr("Divisor N vs. N − 1 na fórmula", "Divisor N vs. N − 1 in formulas")
          )
        )
      )
    )
  )
}

mod_aas_fpc_server <- function(id, modo) {
  shiny::moduleServer(id, function(input, output, session) {
    shiny::observeEvent(input$pop_n, {
      shiny::req(is.finite(input$pop_n))
      max_n <- as.integer(input$pop_n)
      atual <- if (is.finite(input$n_am)) as.integer(input$n_am) else 25L
      # Congela n_am só quando o valor muda de fato; assim sim() não sorteia duas vezes
      if (atual > max_n) shiny::freezeReactiveValue(input, "n_am")
      shiny::updateSliderInput(session, "n_am", max = max_n, value = min(atual, max_n))
    })

    sim <- shiny::reactive({
      shiny::req(input$modo_pop)
      if (identical(input$modo_pop, "livro")) {
        shiny::req(is.finite(input$n_livro))
        enumerar_aas_livro(input$n_livro)
      } else {
        input$sortear
        shiny::req(is.finite(input$pop_n), is.finite(input$n_am))
        simular_aas_fpc(input$pop_n, min(input$n_am, input$pop_n), 500L)
      }
    })

    output$grafico_fpc <- shiny::renderPlot({
      s <- sim()
      p <- paleta_modo(modo())
      rot_com <- tr("Com reposição", "With replacement")
      rot_sem <- tr("Sem reposição", "Without replacement")
      niveis <- c(rot_com, rot_sem)

      if (identical(s$modo_pop, "livro")) {
        chaves_com <- round(s$medias_com, 6)
        chaves_sem <- round(s$medias_sem, 6)
        grade_x <- sort(unique(c(chaves_com, chaves_sem)))
        tab_com <- purrr::map_dbl(grade_x, \(v) mean(chaves_com == v))
        tab_sem <- purrr::map_dbl(grade_x, \(v) mean(chaves_sem == v))

        df <- data.frame(
          x = rep(grade_x, 2L),
          prob = c(tab_com, tab_sem),
          esquema = factor(rep(niveis, each = length(grade_x)), levels = niveis),
          stringsAsFactors = FALSE
        )

        passo_min <- if (length(grade_x) > 1L) min(diff(grade_x)) else 0.5
        largura <- min(0.42, passo_min * 0.78)

        ggplot2::ggplot(df, ggplot2::aes(x = x, y = prob, fill = esquema)) +
          ggplot2::geom_col(position = ggplot2::position_dodge(width = largura), width = largura * 0.9) +
          ggplot2::geom_vline(xintercept = s$pop$mu, colour = paleta_modo(modo())$referencia, linetype = "dashed", linewidth = 0.9) +
          ggplot2::scale_fill_manual(values = c(p$neutro, paleta_modo(modo())$destaque)) +
          ggplot2::scale_x_continuous(breaks = 1:7, labels = rotulos_eixo()) +
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          ggplot2::labs(
            title = sprintf(
              tr("População {1, 3, 5, 5, 7}: N = %d, n = %d (n/N = %s)", "Population {1, 3, 5, 5, 7}: N = %d, n = %d (n/N = %s)"),
              s$pop$pop_n, s$n_am, fmt_pct(s$n_am / s$pop$pop_n, 1)
            ),
            subtitle = sprintf(
              tr("Fator (N − n)/(N − 1) = %s | Linha tracejada: μ = %s", "Factor (N − n)/(N − 1) = %s | Dashed line: μ = %s"),
              fmt_num(s$fpc, 3), fmt_num(s$pop$mu, 1)
            ),
            x = "X̄",
            y = tr("Probabilidade exata P(X̄ = x̄)", "Exact probability P(X̄ = x̄)"),
            fill = NULL
          ) +
          tema_grafico(modo()) +
          ggplot2::theme(legend.position = "top")
      } else if (s$n_am >= s$pop$pop_n) {
        df_com <- data.frame(media = s$medias_com, esquema = factor(rot_com, levels = niveis))

        ggplot2::ggplot(df_com, ggplot2::aes(x = media)) +
          ggplot2::geom_density(fill = p$neutro, colour = p$secundario, alpha = 0.32, linewidth = 0.9) +
          ggplot2::geom_vline(xintercept = s$pop$mu, colour = paleta_modo(modo())$destaque, linewidth = 1.4) +
          ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          ggplot2::labs(
            title = sprintf(
              tr("Censo sem reposição: N = %d, n = %d (n/N = 100%%)", "Census without replacement: N = %d, n = %d (n/N = 100%%)"),
              s$pop$pop_n, s$n_am
            ),
            subtitle = sprintf(
              com_cores(tr("FPC = 0: sem reposição toda amostra devolve exatamente μ = %s (linha {destaque_f})", "FPC = 0: without replacement every sample equals μ = %s ({destaque} line)"), modo()),
              fmt_num(s$pop$mu, 2)
            ),
            x = "X̄",
            y = tr("Densidade (com reposição)", "Density (with replacement)")
          ) +
          tema_grafico(modo())
      } else {
        df <- data.frame(
          media = c(s$medias_com, s$medias_sem),
          esquema = factor(
            c(rep(rot_com, length(s$medias_com)), rep(rot_sem, length(s$medias_sem))),
            levels = niveis
          ),
          stringsAsFactors = FALSE
        )

        ggplot2::ggplot(df, ggplot2::aes(x = media, fill = esquema, colour = esquema)) +
          ggplot2::geom_density(alpha = 0.28, linewidth = 0.9) +
          ggplot2::geom_vline(xintercept = s$pop$mu, colour = paleta_modo(modo())$referencia, linetype = "dashed", linewidth = 0.9) +
          ggplot2::scale_fill_manual(values = c(p$neutro, paleta_modo(modo())$destaque)) +
          ggplot2::scale_colour_manual(values = c(p$secundario, paleta_modo(modo())$destaque)) +
          ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          ggplot2::labs(
            title = sprintf(
              tr("População finita: N = %d, n = %d (n/N = %s)", "Finite population: N = %d, n = %d (n/N = %s)"),
              s$pop$pop_n, s$n_am, fmt_pct(s$n_am / s$pop$pop_n, 1)
            ),
            subtitle = sprintf(
              tr("Fator (N − n)/(N − 1) = %s | Linha tracejada: μ = %s", "Factor (N − n)/(N − 1) = %s | Dashed line: μ = %s"),
              fmt_num(s$fpc, 3), fmt_num(s$pop$mu, 2)
            ),
            x = "X̄", y = tr("Densidade", "Density"), fill = NULL, colour = NULL
          ) +
          tema_grafico(modo()) +
          ggplot2::theme(legend.position = "top")
      }
    })

    output$tabela_fpc <- shiny::renderUI({
      s <- sim()
      col_emp <- if (identical(s$modo_pop, "livro")) {
        tr("Var enumerada", "Enumerated var.")
      } else {
        tr("Var simulada", "Simulated var.")
      }
      df <- data.frame(
        Esquema = c(tr("Com reposição", "With replacement"), tr("Sem reposição", "Without replacement")),
        EPTeo = c(fmt_num(sqrt(s$var_teo_com), 3), fmt_num(sqrt(s$var_teo_sem), 3)),
        VarTeo = c(fmt_num(s$var_teo_com, 3), fmt_num(s$var_teo_sem, 3)),
        VarEmp = c(fmt_num(s$var_emp_com, 3), fmt_num(s$var_emp_sem, 3)),
        stringsAsFactors = FALSE
      )
      names(df) <- c(
        tr("Esquema", "Scheme"),
        tr("EP teórico", "Theoretical SE"),
        tr("Var teórica", "Theoretical var."),
        col_emp
      )
      tabela_html(df, c("", "num", "num", "num"))
    })

    output$resumo_fpc <- shiny::renderUI({
      s <- sim()
      reducao_ep <- 1 - sqrt(s$fpc)
      texto_base <- if (identical(s$modo_pop, "livro")) {
        sprintf(
          tr(
            "Parâmetros exatos: μ = %s, σ² = %s (divisor N) e S² = %s (divisor N − 1). Há %s amostras ordenadas com reposição contra %s sem reposição (%s subconjuntos), com Cov(X₁, X₂) = %s.",
            "Exact parameters: μ = %s, σ² = %s (divisor N), and S² = %s (divisor N − 1). There are %s ordered samples with replacement vs. %s without replacement (%s subsets), with Cov(X₁, X₂) = %s."
          ),
          fmt_num(s$pop$mu, 2),
          fmt_num(s$pop$sigma2_pop, 2),
          fmt_num(s$pop$s2_finita, 2),
          fmt_num(s$n_amostras_com, 0),
          fmt_num(s$n_amostras_sem, 0),
          fmt_num(s$n_comb_sem, 0),
          fmt_num(s$cov_par_sem, 2)
        )
      } else {
        sprintf(
          tr(
            "Nesta população (μ = %s, σ² = %s), amostrar sem reposição reduz a variância para %s do valor com reposição e encolhe o erro padrão em %s.",
            "In this population (μ = %s, σ² = %s), sampling without replacement shrinks the variance to %s of the with-replacement value and cuts the standard error by %s."
          ),
          fmt_num(s$pop$mu, 2),
          fmt_num(s$pop$sigma2_pop, 2),
          fmt_pct(s$fpc, 1),
          fmt_pct(reducao_ep, 1)
        )
      }
      shiny::p(class = "mb-0 small", texto_base)
    })
  })
}
