# =============================================================================
# Script:  mod_origem_t.R (módulo Para ir além: construção formal T = Z / √(U/ν),
#          independência entre X̄ e S² na normal e cobertura em amostra pequena)
# Autor:  Thiago Meireles
# Atualizado: 2026-11-30
#
# Entrada:
#   - funções de modulos/dados.R (carregado por _app_scripts/apps/probabilidade/app.R)
# Saída:
#   - funções mod_origem_t_ui() e mod_origem_t_server()
# =============================================================================

texto_origem_t <- function() {
  tr(
    shiny::withMathJax(
      shiny::p(
        "Por que trocar \\(\\sigma\\) por \\(S\\) leva da normal à \\(t\\) de Student, e não a outra curva",
        "qualquer? Numa amostra \\(X_1, \\dots, X_n\\) independente de uma população \\(N(\\mu, \\sigma^2)\\), o",
        "Teorema 5.3.1 de Casella e Berger reúne três resultados exatos: (1) \\(\\bar{X}\\) e \\(S^2\\) são",
        "independentes; (2) \\(\\bar{X} \\sim N(\\mu, \\sigma^2/n)\\), de modo que a média padronizada",
        "\\(Z = \\frac{\\bar{X} - \\mu}{\\sigma/\\sqrt{n}}\\) segue \\(N(0, 1)\\); e (3) a soma de quadrados reescalada",
        "\\(U = \\frac{(n - 1)S^2}{\\sigma^2}\\) segue uma qui-quadrado com \\(\\nu = n - 1\\) graus de liberdade.",
        "Morettin e Bussab enunciam os mesmos resultados, sem demonstração, no Teorema 12.1, escrito para a amostra",
        "padronizada, e no Corolário 12.1 (seção 12.9). A independência é a parte delicada, uma vez que só vale na",
        "normal. Lukacs (1942) mostrou que, numa população não degenerada com variância finita, \\(\\bar{X}\\) e",
        "\\(S^2\\) são independentes se e somente se a população é normal, e trabalhos posteriores retiraram a",
        "exigência de variância finita."
      ),
      shiny::p(
        "Dividindo o numerador e o denominador da estatística \\(t\\) por \\(\\sigma\\), o parâmetro desconhecido",
        "some e sobra a razão entre duas peças independentes (Casella e Berger, eq. 5.3.5 e Definição 5.3.4;",
        "Morettin e Bussab, Teorema 7.1 da seção 7.7.3, eq. 7.37, e seção 12.10):",
        "\\(T = \\frac{\\bar{X} - \\mu}{S/\\sqrt{n}} = \\frac{Z}{\\sqrt{U / \\nu}}\\). O gráfico de dispersão mostra",
        "de onde vêm as caudas pesadas: mesmo com \\(|Z|\\) moderado (1,2, por exemplo), uma amostra pequena pode",
        "sair com observações próximas entre si por acaso, o que dá \\(S/\\sigma\\) bem abaixo de 1 e joga",
        "\\(|T|\\) para 4 ou 5. Quem usa o corte \\(\\pm 1{,}96\\) da normal e ignora essa oscilação de \\(S\\) tem",
        "um intervalo de 95% que cobre menos do que promete em amostras pequenas."
      ),
      shiny::p(
        "A mesma construção explica outras propriedades da \\(t_\\nu\\) (Casella e Berger, seção 5.3.2). A",
        "densidade cai como potência, \\((1 + t^2/\\nu)^{-(\\nu+1)/2}\\), e não de forma exponencial como",
        "\\(e^{-z^2/2}\\); por isso \\(E(|T|^r) < \\infty\\) só para \\(r < \\nu\\), e a função geradora de momentos",
        "não existe para nenhum \\(\\nu\\) finito. O livro enuncia a versão para momentos inteiros, em que a",
        "\\(t_\\nu\\) tem só \\(\\nu - 1\\) momentos. E se a população não for normal, como a exponencial? Nesse caso,",
        "\\(\\bar{X}\\) e \\(S^2\\) passam a ter correlação positiva, já que amostras com valores na cauda direita têm",
        "média alta e desvio padrão alto ao mesmo tempo, e essa correlação não some com \\(n\\) (na exponencial, fica",
        "perto de 0,71). Em amostras pequenas, ela deixa \\(T\\) assimétrica. Com \\(n\\) grande, no entanto, o que",
        "some é o efeito da correlação, e não ela própria: \\(S/\\sigma\\) se concentra em 1, e o Teorema Central do",
        "Limite, junto com o Teorema de Slutsky, recupera a aproximação normal (Casella e Berger, Teoremas 5.5.15 e",
        "5.5.17 e Exemplo 5.5.18)."
      ),
      shiny::p(
        shiny::strong("Experimente:"),
        "com população normal e \\(n = 4\\) (\\(\\nu = 3\\)), veja a independência no gráfico da direita",
        "(\\(\\text{corr}(Z, S/\\sigma) \\approx 0\\)) e a cobertura com \\(\\pm 1{,}96\\) cair para perto de 86%,",
        "contra 95% com \\(t_{3;\\,0{,}975} = 3{,}182\\). Depois troque para a exponencial: \\(Z\\) e",
        "\\(S/\\sigma\\) passam a andar juntos (correlação perto de 0,77), e nem o corte da \\(t\\) salva o",
        "intervalo, que cobre cerca de 88%. Quase todo o erro fica na cauda esquerda (11% contra 0,5% na direita)."
      )
    ),
    shiny::withMathJax(
      shiny::p(
        "Why does replacing \\(\\sigma\\) with \\(S\\) turn the normal into Student's \\(t\\) rather than some other",
        "curve? For an i.i.d. sample \\(X_1, \\dots, X_n\\) from \\(N(\\mu, \\sigma^2)\\), Casella and Berger's",
        "Theorem 5.3.1 brings together three exact results: (1) \\(\\bar{X}\\) and \\(S^2\\) are independent;",
        "(2) \\(\\bar{X} \\sim N(\\mu, \\sigma^2/n)\\), so the standardized mean",
        "\\(Z = \\frac{\\bar{X} - \\mu}{\\sigma/\\sqrt{n}}\\) follows \\(N(0, 1)\\); and (3) the rescaled sum of squares",
        "\\(U = \\frac{(n - 1)S^2}{\\sigma^2}\\) follows a chi-squared distribution with \\(\\nu = n - 1\\) degrees of",
        "freedom. Morettin and Bussab state the same results, without proof, in Theorem 12.1, written for the",
        "standardized sample, and in Corollary 12.1 (section 12.9). Independence is the delicate part, since it",
        "holds only under the normal. Lukacs (1942) showed that, for a non-degenerate population with finite",
        "variance, \\(\\bar{X}\\) and \\(S^2\\) are independent if and only if the population is normal, and later",
        "work removed the finite-variance condition."
      ),
      shiny::p(
        "Dividing numerator and denominator of the \\(t\\)-statistic by \\(\\sigma\\) cancels the unknown parameter",
        "and leaves the ratio of two independent pieces (Casella and Berger, eq. 5.3.5 and Definition 5.3.4;",
        "Morettin and Bussab, Theorem 7.1 in section 7.7.3, eq. 7.37, and section 12.10):",
        "\\(T = \\frac{\\bar{X} - \\mu}{S/\\sqrt{n}} = \\frac{Z}{\\sqrt{U / \\nu}}\\). The scatterplot shows where the",
        "heavy tails come from: even with a modest \\(|Z|\\) (say, 1.2), a small sample can come out tightly",
        "clustered by accident, which gives \\(S/\\sigma\\) well below 1 and sends \\(|T|\\) to 4 or 5. Using the",
        "normal cutoff \\(\\pm 1.96\\) while ignoring that swing in \\(S\\) leaves a nominal 95% interval covering",
        "less than it promises in small samples."
      ),
      shiny::p(
        "The same construction explains other traits of \\(t_\\nu\\) (Casella and Berger, section 5.3.2). Its",
        "density decays as a power, \\((1 + t^2/\\nu)^{-(\\nu+1)/2}\\), rather than exponentially like",
        "\\(e^{-z^2/2}\\); that is why \\(E(|T|^r) < \\infty\\) only for \\(r < \\nu\\), and the moment generating",
        "function does not exist for any finite \\(\\nu\\). The book states the integer-moment version, in which",
        "\\(t_\\nu\\) has only \\(\\nu - 1\\) moments. What if the population is not normal, such as an exponential?",
        "In that case \\(\\bar{X}\\) and \\(S^2\\) become positively correlated, since samples with draws in the right",
        "tail have a high mean and a high spread at once, and that correlation does not vanish as \\(n\\) grows (for",
        "the exponential it stays near 0.71). In small samples it makes \\(T\\) skewed. For large \\(n\\), however,",
        "what vanishes is the effect of the correlation, not the correlation itself: \\(S/\\sigma\\) concentrates at",
        "1, and the Central Limit Theorem, together with Slutsky's theorem, restores the normal approximation",
        "(Casella and Berger, Theorems 5.5.15 and 5.5.17 and Example 5.5.18)."
      ),
      shiny::p(
        shiny::strong("Try it:"),
        "with a normal population and \\(n = 4\\) (\\(\\nu = 3\\)), note the independence in the right-hand plot",
        "(\\(\\text{corr}(Z, S/\\sigma) \\approx 0\\)) and see coverage under \\(\\pm 1.96\\) drop to about 86%,",
        "versus 95% with \\(t_{3,\\,0.975} = 3.182\\). Then switch to the exponential: \\(Z\\) and \\(S/\\sigma\\)",
        "move together (correlation near 0.77), and not even the \\(t\\) cutoff rescues the interval, which covers",
        "about 88%. Almost all of the misses fall in the left tail (11% versus 0.5% on the right)."
      )
    )
  )
}

cuidados_origem_t <- function() {
  tr(
    c(
      "Independência exclusiva da normal" = paste(
        "numa população não degenerada com variância finita, X̄ e S² só são independentes se ela for normal (Lukacs, 1942). Sob assimetria, como na",
        "exponencial, Z e S/σ ficam positivamente correlacionados, e o corte da t também perde cobertura em",
        "amostras pequenas."
      ),
      "E(S²) = σ², mas E(S) < σ" = paste(
        "S² é não viesado para σ², porém a raiz quadrada puxa a média para baixo pela desigualdade de Jensen (Casella e Berger, Teorema 4.7.7).",
        "Essa oscilação de S/σ abaixo de 1 é o que joga |T| para as caudas."
      ),
      "Recorte do histograma e caudas" = paste(
        "as barras param em [−6; 6], mas as amostras fora do intervalo continuam no denominador da densidade;",
        "com gl pequenos, caudas extremas ficam fora da janela."
      )
    ),
    c(
      "Independence holds only for the normal" = paste(
        "for a non-degenerate parent population with finite variance, X̄ and S² are independent only if it is normal (Lukacs, 1942). Under skewness,",
        "as in the exponential, Z and S/σ become positively correlated, so even the t cutoff loses coverage in",
        "small samples."
      ),
      "E(S²) = σ², yet E(S) < σ" = paste(
        "S² is unbiased for σ², but taking the square root pulls the mean down by Jensen's inequality (Casella and Berger, Theorem 4.7.7). Those",
        "low draws of S/σ are what push |T| out into the tails."
      ),
      "Histogram window and tails" = paste(
        "the bars stop at [−6, 6], while samples outside that window remain in the density denominator; for",
        "small df, extreme tail draws fall off the plot."
      )
    )
  )
}

mod_origem_t_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 300,
      shiny::radioButtons(
        ns("pop"), tr("População de origem", "Parent population"),
        choices = stats::setNames(
          c("normal", "exponencial"),
          tr(
            c("Normal N(0, 1): hipótese exata da t", "Exponencial(1): assimétrica (X̄ e S² dependentes)"),
            c("Normal N(0, 1): exact t assumption", "Exponential(1): skewed (X̄ and S² dependent)")
          )
        )
      ),
      shiny::sliderInput(ns("n"), tr("Tamanho da amostra (n = ν + 1)", "Sample size (n = ν + 1)"), min = 3, max = 50, value = 5, step = 1),
      shiny::sliderInput(ns("k_rep"), tr("Amostras simuladas", "Simulated samples"), min = 500, max = 5000, value = 2000, step = 500, sep = sep_milhar()),
      shiny::actionButton(ns("sortear"), tr("Simular novamente", "Simulate again"), class = "btn-primary", icon = shiny::icon("dice"))
    ),
    bslib::layout_columns(
      fill = FALSE,
      bslib::value_box(
        title = tr("Cobertura usando ± 1,96 (Z)", "Coverage using ± 1.96 (Z)"),
        value = shiny::textOutput(ns("cob_z")),
        tr("Nominal desejado: 95,0%", "Target nominal level: 95.0%"),
        theme = "info"
      ),
      bslib::value_box(
        title = shiny::textOutput(ns("titulo_cob_t")),
        value = shiny::textOutput(ns("cob_t")),
        shiny::textOutput(ns("corte_t_txt")),
        theme = "primary"
      ),
      bslib::value_box(
        title = tr("Correlação entre Z e S/σ", "Correlation between Z and S/σ"),
        value = shiny::textOutput(ns("corr_zs")),
        shiny::textOutput(ns("corr_desc")),
        theme = NULL
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(6, 6)),
      bslib::card(full_screen = TRUE, bslib::card_body(shiny::plotOutput(ns("grafico_hist"), height = "420px"))),
      bslib::card(full_screen = TRUE, bslib::card_body(shiny::plotOutput(ns("grafico_disp"), height = "420px")))
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(texto_origem_t())
      ),
      cartao_cuidados(tr("Cuidados", "Watch out"), cuidados_origem_t())
    )
  )
}

mod_origem_t_server <- function(id, modo = shiny::reactive("light")) {
  shiny::moduleServer(id, function(input, output, session) {

    n_deb <- shiny::debounce(shiny::reactive(input$n), 250)
    k_deb <- shiny::debounce(shiny::reactive(input$k_rep), 250)

    nu <- shiny::reactive({
      shiny::req(n_deb())
      n_deb() - 1L
    })
    corte_t <- shiny::reactive(stats::qt(0.975, df = nu()))

    sim <- shiny::reactive({
      input$sortear
      shiny::req(n_deb(), k_deb(), input$pop)
      simular_pivote_t(n_deb(), k_deb(), input$pop)
    })

    output$cob_z <- shiny::renderText(fmt_pct(mean(abs(sim()$t) <= stats::qnorm(0.975)), 1))
    output$titulo_cob_t <- shiny::renderText(sprintf(tr("Cobertura usando ± t(%d)", "Coverage using ± t(%d)"), nu()))
    output$cob_t <- shiny::renderText(fmt_pct(mean(abs(sim()$t) <= corte_t()), 1))
    output$corte_t_txt <- shiny::renderText(sprintf(tr("Corte t(0,975; %d gl) = ± %s", "Cutoff t(0.975, %d df) = ± %s"), nu(), fmt_num(corte_t(), 3)))

    output$corr_zs <- shiny::renderText(fmt_num(stats::cor(sim()$z, sim()$s_sobre_sigma), 3))
    output$corr_desc <- shiny::renderText({
      if (identical(input$pop, "normal")) {
        tr("Na normal: X̄ e S² são independentes (Teo. 5.3.1)", "Under normality: X̄ and S² are independent (Thm. 5.3.1)")
      } else {
        tr("Fora da normal: média e DP correlacionados", "Non-normal: sample mean and SD are correlated")
      }
    })

    output$grafico_hist <- shiny::renderPlot({
      pal <- paleta_modo(modo())
      barras <- histograma_recortado(sim()$t, lim = 6)
      xs <- seq(-6, 6, length.out = 600)
      nomes_c <- tr(
        c(sprintf("t teórica (%d gl)", nu()), "Normal padrão Z"),
        c(sprintf("Theoretical t (%d df)", nu()), "Standard normal Z")
      )
      curvas <- rbind(
        data.frame(x = xs, y = stats::dt(xs, df = nu()), curva = nomes_c[1]),
        data.frame(x = xs, y = stats::dnorm(xs), curva = nomes_c[2])
      )
      curvas$curva <- factor(curvas$curva, levels = nomes_c)

      ggplot2::ggplot() +
        ggplot2::geom_rect(
          data = barras,
          ggplot2::aes(xmin = inf, xmax = sup, ymin = 0, ymax = densidade),
          fill = cores_app$destaque, colour = pal$fundo, alpha = 0.72
        ) +
        ggplot2::geom_line(
          data = curvas, ggplot2::aes(x = x, y = y, colour = curva, linetype = curva),
          linewidth = 1.1
        ) +
        # Mesmas cores da aba 1: t em linha cheia, Z em tracejado vermelho
        ggplot2::scale_colour_manual(values = c(pal$linha, cores_app$referencia), name = NULL) +
        ggplot2::scale_linetype_manual(values = c("solid", "dashed"), name = NULL) +
        ggplot2::coord_cartesian(xlim = c(-6, 6)) +
        ggplot2::scale_x_continuous(breaks = seq(-6, 6, 2), labels = rotulos_eixo()) +
        ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
        ggplot2::labs(
          # plotmath: o X̄ em Unicode sai com a barra deslocada e o ν parece um v na fonte do gráfico (por isso n − 1)
          title = tr(
            quote(bold("Distribuição simulada de" ~ T == (bar(X) - mu) / (S / sqrt(n)))),
            quote(bold("Simulated distribution of" ~ T == (bar(X) - mu) / (S / sqrt(n))))
          ),
          subtitle = sprintf(tr("n = %d (%d gl) | %s amostras", "n = %d (%d df) | %s samples"), n_deb(), nu(), fmt_num(k_deb(), 0)),
          x = "T", y = tr("Densidade", "Density"),
          caption = tr(
            "Barras: valores simulados em [−6; 6]; a densidade usa todas as amostras, inclusive as que caem fora",
            "Bars: simulated values in [−6, 6]; the density uses all samples, including those that fall outside"
          )
        ) +
        tema_grafico(modo()) +
        ggplot2::theme(legend.position = "top", legend.justification = "left")
    }, alt = shiny::reactive({
      sprintf(
        tr(
          "Histograma da estatística T simulada com n = %d (%d gl) comparado às curvas teóricas t e normal padrão Z.",
          "Histogram of simulated T statistic with n = %d (%d df) compared with theoretical t and standard normal Z curves."
        ),
        n_deb(), nu()
      )
    }))

    output$grafico_disp <- shiny::renderPlot({
      pal <- paleta_modo(modo())
      s <- sim()
      d <- data.frame(
        z = s$z,
        escala = s$s_sobre_sigma,
        fora_z = abs(s$t) > 1.96
      )
      if (nrow(d) > 1200) d <- d[seq_len(1200), ]

      ggplot2::ggplot(d, ggplot2::aes(x = z, y = escala, colour = fora_z)) +
        ggplot2::geom_hline(yintercept = 1, colour = pal$secundario, linetype = "dashed") +
        ggplot2::geom_abline(intercept = 0, slope = 1 / 1.96, colour = cores_app$referencia, linetype = "dotted") +
        ggplot2::geom_abline(intercept = 0, slope = -1 / 1.96, colour = cores_app$referencia, linetype = "dotted") +
        ggplot2::geom_point(alpha = 0.55, size = 1.9) +
        ggplot2::scale_colour_manual(
          values = c(`FALSE` = cores_app$destaque, `TRUE` = cores_app$referencia),
          labels = tr(c("|T| ≤ 1,96", "|T| > 1,96"), c("|T| ≤ 1.96", "|T| > 1.96")),
          name = NULL
        ) +
        ggplot2::coord_cartesian(xlim = c(-4, 4), ylim = c(0, max(2.5, stats::quantile(d$escala, 0.99)))) +
        ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
        ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
        ggplot2::labs(
          title = tr("Numerador Z contra denominador S/σ", "Numerator Z versus denominator S/σ"),
          subtitle = tr("Pontos abaixo do V pontilhado têm |T| = |Z| / (S/σ) > 1,96", "Points below the dotted V have |T| = |Z| / (S/σ) > 1.96"),
          x = quote(Z == (bar(X) - mu) / (sigma / sqrt(n))), y = quote(S / sigma == sqrt(U / (n - 1))),
          caption = tr("Quando S/σ sai pequeno por acaso, |T| fica grande mesmo com |Z| < 1,96", "When S/σ happens to be small, |T| grows large even for |Z| < 1.96")
        ) +
        tema_grafico(modo()) +
        ggplot2::theme(legend.position = "top", legend.justification = "left")
    }, alt = shiny::reactive({
      tr(
        "Gráfico de dispersão entre o numerador Z e o denominador S/σ, destacando os pontos com |T| > 1,96 abaixo do V pontilhado.",
        "Scatterplot of numerator Z against denominator S/σ, highlighting points with |T| > 1.96 below the dotted V."
      )
    }))
  })
}
