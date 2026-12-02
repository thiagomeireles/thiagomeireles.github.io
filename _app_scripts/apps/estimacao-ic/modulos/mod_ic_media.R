# =============================================================================
# Script:  mod_ic_media.R (Aba 2: IC para a média e cobertura frequentista)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-02
#
# Entrada:
#   - Tamanho amostral n, confiança γ, desvio padrão σ e método (t com S,
#     Z com σ conhecido ou Z aproximado com S)
# Saída:
#   - 100 intervalos de confiança simultâneos sobre as mesmas amostras, cobertura
#     teórica vs. observada e aplicação aos dados de anorexia (Agresti & Finlay, Ex. 5.5)
# =============================================================================

texto_ic_media <- function() {
  tr(
    shiny::withMathJax(
      shiny::p(
        "Trocar um único número \\(\\bar{x}\\) por um intervalo \\([L(\\mathbf{x}), U(\\mathbf{x})]\\) sacrifica",
        "precisão pontual em troca de uma garantia quantificável sobre o método de estimação (Casella e Berger,",
        "Definições 9.1.1 e 9.1.4; Agresti e Finlay, seção 5.1). Numa amostra normal com \\(\\sigma\\) conhecido, a",
        "quantidade pivotal \\(Z = (\\bar{X} - \\mu)/(\\sigma/\\sqrt{n}) \\sim N(0, 1)\\) inverte o teste bilateral",
        "para gerar \\(\\bar{X} \\pm z_{\\alpha/2}\\,\\sigma/\\sqrt{n}\\), de largura fixa e cobertura exata",
        "\\(\\gamma = 1 - \\alpha\\) (Morettin e Bussab, seção 11.6; Casella e Berger, Exemplos 9.2.1 e 9.2.10).",
        "Pelo Teorema 9.3.2 de Casella e Berger (com o Exercício 9.39), dividir \\(\\alpha\\) igualmente entre as duas",
        "caudas minimiza o comprimento do intervalo porque a densidade do pivô é unimodal e simétrica."
      ),
      shiny::p(
        "Na prática, \\(\\sigma\\) quase nunca é conhecido e precisa ser estimado por \\(S\\), de modo que o erro",
        "padrão estimado passa a ser \\(\\text{ep}(\\bar{X}) = S/\\sqrt{n}\\) (Morettin e Bussab, seção 11.7; Agresti",
        "e Finlay, seção 5.3). Como \\(S\\) varia de amostra para amostra, tanto o centro \\(\\bar{X}\\) quanto o",
        "comprimento do intervalo passam a oscilar. Sob normalidade, o pivô \\(T = (\\bar{X} - \\mu)/(S/\\sqrt{n})\\)",
        "segue a distribuição \\(t\\) de Student com \\(n - 1\\) graus de liberdade (Morettin e Bussab, seção 12.10;",
        "Agresti e Finlay, seção 5.3; Casella e Berger, Exemplo 9.2.10, eq. 9.2.14). Por outro lado, manter o corte",
        "normal \\(z_{\\alpha/2}\\) junto de \\(S/\\sqrt{n}\\) ignora a variabilidade de \\(S\\) e produz cobertura",
        "verdadeira \\(P(|T_{n-1}| \\le z_{\\alpha/2}) < \\gamma\\): para \\(\\gamma = 95\\%\\), a cobertura real cai",
        "a \\(87{,}8\\%\\) com \\(n = 5\\) e fica em \\(93{,}0\\%\\) com \\(n = 15\\), caso que Casella e Berger (Exemplo",
        "10.4.4, Tabela 10.4.1) simulam e encontram \\(0{,}931\\)."
      ),
      shiny::p(
        "Como o aplicativo aplica os três métodos e qualquer nível \\(\\gamma\\) exatamente às mesmas 100 amostras",
        "sorteadas, é possível isolar duas trocas estruturais (Agresti e Finlay, seções 5.2 e 5.3): aumentar",
        "\\(\\gamma\\) alarga cada barra para reduzir as falhas de cobertura, enquanto quadruplicar \\(n\\) corta a margem",
        "de erro pela metade. No exemplo clínico ao lado (Agresti e Finlay, Exemplo 5.5, pp. 120–122, \\(n = 29\\)",
        "meninas em terapia cognitivo-comportamental para anorexia), passar de \\(\\gamma = 95\\%\\) para \\(99\\%\\)",
        "amplia o intervalo de \\([0{,}24;\\,5{,}80]\\) para \\([-0{,}73;\\,6{,}77]\\) libras, fazendo o zero entrar",
        "na faixa plausível."
      ),
      shiny::p(
        class = "mb-0",
        shiny::strong("Experimente:"),
        " fixe \\(n = 5\\) e \\(\\gamma = 95\\%\\), e alterne o seletor entre \"\\(t\\) de Student com \\(S\\)\" e",
        "\"\\(Z\\) aproximado com \\(S\\)\" sem sortear novas amostras: os centros \\(\\bar{X}\\) não se movem, mas",
        "as barras encolhem de \\(\\pm 2{,}776\\,S/\\sqrt{n}\\) para \\(\\pm 1{,}960\\,S/\\sqrt{n}\\) e vários",
        "intervalos deixam de cobrir \\(\\mu = 50\\). Depois suba \\(n\\) para 60 e veja os dois métodos convergirem."
      )
    ),
    shiny::withMathJax(
      shiny::p(
        "Replacing a single point estimate \\(\\bar{x}\\) with an interval \\([L(\\mathbf{x}), U(\\mathbf{x})]\\) trades",
        "point precision for a quantifiable guarantee on the estimation procedure (Casella and Berger, Definitions",
        "9.1.1 and 9.1.4; Agresti and Finlay, section 5.1). In a normal sample with known \\(\\sigma\\), the pivotal",
        "quantity \\(Z = (\\bar{X} - \\mu)/(\\sigma/\\sqrt{n}) \\sim N(0, 1)\\) inverts the two-sided test to yield",
        "\\(\\bar{X} \\pm z_{\\alpha/2}\\,\\sigma/\\sqrt{n}\\), which has fixed width and exact coverage",
        "\\(\\gamma = 1 - \\alpha\\) (Morettin and Bussab, section 11.6; Casella and Berger, Examples 9.2.1 and 9.2.10).",
        "By Casella and Berger's Theorem 9.3.2 (with Exercise 9.39), splitting \\(\\alpha\\) equally between both tails",
        "minimizes interval length because the pivot's density is unimodal and symmetric."
      ),
      shiny::p(
        "In practice, \\(\\sigma\\) is almost never known and must be estimated by \\(S\\), turning the estimated",
        "standard error into \\(\\text{se}(\\bar{X}) = S/\\sqrt{n}\\) (Morettin and Bussab, section 11.7; Agresti and",
        "Finlay, section 5.3). Since \\(S\\) fluctuates across samples, both the center \\(\\bar{X}\\) and the interval",
        "width become random. Under normality, the pivot \\(T = (\\bar{X} - \\mu)/(S/\\sqrt{n})\\) follows Student's",
        "\\(t\\) distribution with \\(n - 1\\) degrees of freedom (Morettin and Bussab, section 12.10; Agresti and",
        "Finlay, section 5.3; Casella and Berger, Example 9.2.10, eq. 9.2.14). Keeping the normal cutoff \\(z_{\\alpha/2}\\)",
        "alongside \\(S/\\sqrt{n}\\), on the other hand, ignores the sampling variability of \\(S\\) and yields actual",
        "coverage \\(P(|T_{n-1}| \\le z_{\\alpha/2}) < \\gamma\\): at nominal \\(\\gamma = 95\\%\\), true coverage",
        "drops to \\(87.8\\%\\) when \\(n = 5\\) and sits at \\(93.0\\%\\) when \\(n = 15\\), the case Casella and Berger",
        "(Example 10.4.4, Table 10.4.1) simulate, finding \\(0.931\\)."
      ),
      shiny::p(
        "Because the app evaluates all three methods and any confidence level \\(\\gamma\\) on the exact same 100",
        "drawn samples, two structural tradeoffs stand out clearly (Agresti and Finlay, sections 5.2 and 5.3): raising",
        "\\(\\gamma\\) widens every bar to cut down coverage misses, whereas quadrupling \\(n\\) halves the margin of error.",
        "In the clinical dataset on the right (Agresti and Finlay, Example 5.5, pp. 120–122, \\(n = 29\\) girls in",
        "cognitive behavioral therapy for anorexia), moving from \\(\\gamma = 95\\%\\) to \\(99\\%\\) widens the",
        "interval from \\([0.24,\\,5.80]\\) to \\([-0.73,\\,6.77]\\) pounds, bringing zero into the plausible range."
      ),
      shiny::p(
        class = "mb-0",
        shiny::strong("Try it:"),
        " set \\(n = 5\\) and \\(\\gamma = 95\\%\\), then toggle between \"Student's \\(t\\) with \\(S\\)\" and",
        "\"Approximate \\(Z\\) with \\(S\\)\" without drawing new samples: the centers \\(\\bar{X}\\) stay put, but",
        "the bars shrink from \\(\\pm 2.776\\,S/\\sqrt{n}\\) to \\(\\pm 1.960\\,S/\\sqrt{n}\\) and several",
        "intervals stop covering \\(\\mu = 50\\). Then raise \\(n\\) to 60 and watch the two methods converge."
      )
    )
  )
}

cuidados_ic_media <- function() {
  tr(
    list(
      "O parâmetro não é aleatório" = paste(
        "depois de calculado [48,2; 51,9], μ = 50 está ou não está lá dentro (probabilidade 0 ou 1 na leitura",
        "frequentista); os 95% referem-se à fração de intervalos que cobrem μ em amostras repetidas (Morettin e Bussab, seção 11.6; Agresti e Finlay, seção 5.2; Casella e Berger, seção 9.2.4)."
      ),
      "Robustez e falta de aleatorização" = paste(
        "o intervalo t é robusto a desvios moderados da normalidade, sobretudo com n > 15, mas perde validade sob",
        "assimetria extrema ou outliers severos e nunca corrige amostra não probabilística (Agresti e Finlay, seção 5.3, p. 122)."
      ),
      "Apenas erro amostral" = paste(
        "a margem de erro t · S/√n mede somente a flutuação do sorteio aleatório; não resposta, erro de mensuração e",
        "efeito de desenho por conglomerados ampliam a incerteza real além das extremidades reportadas (Agresti e Finlay, Exemplo 5.4, p. 117)."
      ),
      "Confiança vs. predição" = paste(
        "o IC cobre a média fixa μ; prever uma nova observação individual X_{n+1} exige o intervalo de predição",
        "X̄ ± t · S√(1 + 1/n), que não encolhe a zero quando n cresce (Casella e Berger, Miscellanea 9.5.4, dão a",
        "versão com σ conhecido, X̄ ± z · σ√(1 + 1/n))."
      )
    ),
    list(
      "The parameter is not random" = paste(
        "once [48.2, 51.9] is computed, μ = 50 is either inside it or not (probability 0 or 1 in the frequentist",
        "view); the 95% refers to the long-run proportion of intervals covering μ across repeated samples (Morettin and Bussab, section 11.6; Agresti and Finlay, section 5.2; Casella and Berger, section 9.2.4)."
      ),
      "Robustness and randomization" = paste(
        "the t interval is robust to moderate departures from normality, especially for n > 15, yet breaks down under",
        "severe skewness or extreme outliers and never rescues a non-random sample (Agresti and Finlay, section 5.3, p. 122)."
      ),
      "Sampling error only" = paste(
        "the margin of error t · S/√n captures random sampling fluctuation alone; nonresponse, measurement error and",
        "cluster design effects widen true uncertainty beyond the reported bounds (Agresti and Finlay, Example 5.4, p. 117)."
      ),
      "Confidence vs. prediction" = paste(
        "a CI covers the fixed mean μ; predicting a single future observation X_{n+1} requires the prediction interval",
        "X̄ ± t · S√(1 + 1/n), which does not shrink to zero as n grows (Casella and Berger, Miscellanea 9.5.4, give",
        "the known-σ version, X̄ ± z · σ√(1 + 1/n))."
      )
    )
  )
}

mod_ic_media_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 325,
      shiny::sliderInput(ns("n_ic"), tr("Tamanho da amostra n", "Sample size n"), min = 5, max = 60, value = 15, step = 5),
      shiny::sliderInput(ns("gama_ic"), tr("Nível de confiança γ", "Confidence level γ"), min = 0.80, max = 0.99, value = 0.95, step = 0.01),
      shiny::sliderInput(ns("sigma_ic"), tr("Desvio padrão populacional σ", "Population standard deviation σ"), min = 2, max = 15, value = 5, step = 1),
      shiny::radioButtons(
        ns("metodo_ic"),
        tr("Construção do intervalo", "Interval construction"),
        choices = stats::setNames(
          c("t_s", "z_sigma", "z_s"),
          tr(
            c(
              "t de Student com S (σ desconhecido, exato)",
              "Normal Z com σ conhecido (largura fixa)",
              "Normal Z aproximado com S (subcobre em n pequeno)"
            ),
            c(
              "Student's t with S (unknown σ, exact)",
              "Normal Z with known σ (fixed width)",
              "Approximate normal Z with S (undercovers at small n)"
            )
          )
        ),
        selected = "t_s"
      ),
      shiny::actionButton(ns("sortear"), tr("Sortear 100 novas amostras", "Draw 100 new samples"), class = "btn-sm btn-primary mt-1", icon = shiny::icon("dice"))
    ),
    bslib::layout_columns(
      fill = FALSE,
      bslib::value_box(
        title = tr("Cobertura nestas 100 amostras", "Coverage in these 100 samples"),
        value = shiny::textOutput(ns("vb_cob_obs")),
        shiny::textOutput(ns("vb_cob_teo")),
        theme = "primary"
      ),
      bslib::value_box(
        title = tr("Valor crítico usado", "Critical score used"),
        value = shiny::textOutput(ns("vb_crit")),
        shiny::textOutput(ns("vb_crit_sub")),
        theme = "info"
      ),
      bslib::value_box(
        title = tr("Largura média observada", "Observed mean width"),
        value = shiny::textOutput(ns("vb_larg")),
        shiny::textOutput(ns("vb_larg_sub")),
        theme = NULL
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(8, 4)),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(tr("100 intervalos simultâneos para μ = 50", "100 simultaneous intervals for μ = 50")),
        bslib::card_body(shiny::plotOutput(ns("grafico_ics"), height = "430px"))
      ),
      bslib::card(
        bslib::card_header(tr("Exemplo real: anorexia (Agresti & Finlay, Ex. 5.5)", "Real dataset: anorexia (Agresti & Finlay, Ex. 5.5)")),
        bslib::card_body(shiny::uiOutput(ns("resumo_anorexia")))
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(texto_ic_media())
      ),
      cartao_cuidados(tr("Cuidados", "Watch out"), cuidados_ic_media())
    )
  )
}

mod_ic_media_server <- function(id, modo = shiny::reactive("light")) {
  shiny::moduleServer(id, function(input, output, session) {
    n_deb <- shiny::debounce(shiny::reactive(input$n_ic), 250)
    sigma_deb <- shiny::debounce(shiny::reactive(input$sigma_ic), 250)

    mat_z <- shiny::reactive({
      input$sortear
      sortear_amostras_media(n_max = 60L, n_ics = 100L)
    })

    ics <- shiny::reactive({
      shiny::req(is.finite(n_deb()), is.finite(input$gama_ic), is.finite(sigma_deb()), input$metodo_ic)
      calcular_ics_media(
        mat_z(),
        n = n_deb(),
        gama = input$gama_ic,
        sigma = sigma_deb(),
        metodo = input$metodo_ic
      )
    })

    output$vb_cob_obs <- shiny::renderText({
      r <- ics()
      sprintf(tr("%d de 100 (%s)", "%d out of 100 (%s)"), r$n_ok, fmt_pct(r$cob_obs, 0))
    })

    output$vb_cob_teo <- shiny::renderText({
      r <- ics()
      sprintf(
        tr("Cobertura teórica exata: %s", "Exact theoretical coverage: %s"),
        fmt_pct(r$cob_teo, 1)
      )
    })

    output$vb_crit <- shiny::renderText({
      sprintf("± %s", fmt_num(ics()$crit, 3))
    })

    output$vb_crit_sub <- shiny::renderText({
      r <- ics()
      if (identical(r$metodo, "t_s")) {
        sprintf(tr("Distribuição t com %d gl", "Student's t with %d df"), r$n - 1L)
      } else if (identical(r$metodo, "z_sigma")) {
        tr("Normal padrão Z (σ conhecido)", "Standard normal Z (known σ)")
      } else {
        sprintf(tr("Z sem ajuste para %d gl (t = %s)", "Unadjusted Z at %d df (t = %s)"), r$n - 1L, fmt_num(stats::qt((1 + r$gama) / 2, r$n - 1L), 3))
      }
    })

    output$vb_larg <- shiny::renderText({
      fmt_num(ics()$larg_media, 3)
    })

    output$vb_larg_sub <- shiny::renderText({
      r <- ics()
      if (identical(r$metodo, "z_sigma")) {
        tr("Largura constante em todas as amostras", "Constant width across all samples")
      } else {
        tr("Largura aleatória (depende de S em cada amostra)", "Random width (depends on S in each sample)")
      }
    })

    output$grafico_ics <- shiny::renderPlot({
      r <- ics()
      df <- r$df
      p <- paleta_modo(modo())

      ggplot2::ggplot(df, ggplot2::aes(y = id, x = xbar, xmin = inf, xmax = sup, colour = cobre)) +
        ggplot2::geom_linerange(linewidth = 0.72) +
        ggplot2::geom_point(size = 1.3) +
        ggplot2::geom_vline(xintercept = r$mu, colour = p$linha, linetype = "dashed", linewidth = 0.9) +
        ggplot2::scale_colour_manual(
          values = c("TRUE" = p$destaque, "FALSE" = p$referencia),
          labels = c("TRUE" = tr("Contém μ = 50", "Covers μ = 50"), "FALSE" = tr("Não contém μ = 50", "Misses μ = 50"))
        ) +
        ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
        ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
        ggplot2::labs(
          title = sprintf(
            tr("Cobertura observada: %s | teórica: %s", "Observed coverage: %s | theoretical: %s"),
            fmt_pct(r$cob_obs, 0), fmt_pct(r$cob_teo, 1)
          ),
          subtitle = sprintf(
            tr("n = %d, σ = %s, nível nominal γ = %s", "n = %d, σ = %s, nominal level γ = %s"),
            r$n, fmt_num(r$sigma, 0), fmt_pct(r$gama, 0)
          ),
          x = tr("Intervalo para μ", "Interval for μ"),
          y = tr("Amostra (1 a 100)", "Sample (1 to 100)"),
          caption = tr(
            "Alterar γ ou o método recalcula os intervalos sobre as mesmas 100 amostras",
            "Changing γ or the method recomputes the intervals on the same 100 samples"
          ),
          colour = NULL
        ) +
        tema_grafico(modo()) +
        ggplot2::theme(legend.position = "top", legend.justification = "left")
    }, alt = shiny::reactive({
      r <- ics()
      sprintf(
        tr(
          "Gráfico de 100 intervalos de confiança para μ = 50 com n = %d e γ = %s, destacando %d que cobrem μ e %d que erram.",
          "Plot of 100 confidence intervals for μ = 50 with n = %d and γ = %s, highlighting %d covering μ and %d missing μ."
        ),
        r$n, fmt_pct(r$gama, 0), r$n_ok, 100L - r$n_ok
      )
    }))

    output$resumo_anorexia <- shiny::renderUI({
      shiny::req(is.finite(input$gama_ic))
      an <- ic_anorexia_af(input$gama_ic)
      inclui_zero <- (an$inf <= 0) && (0 <= an$sup)

      df <- data.frame(
        Medida = c(
          tr("Amostra (gl)", "Sample (df)"),
          tr("Média x̄ (mediana)", "Mean x̄ (median)"),
          tr("DP S e erro padrão S/√n", "SD S and SE S/√n"),
          sprintf(tr("Escore t (%s)", "t-score (%s)"), fmt_pct(input$gama_ic, 0)),
          sprintf(tr("IC %s (em lb)", "%s CI (in lb)"), fmt_pct(input$gama_ic, 0))
        ),
        Valor = c(
          sprintf("%d (%d)", an$n, an$gl),
          sprintf("%s (%s)", fmt_num(an$xbar, 2), fmt_num(an$mediana, 1)),
          sprintf("%s | %s", fmt_num(an$s, 2), fmt_num(an$ep, 2)),
          fmt_num(an$t_crit, 3),
          fmt_ic(an$inf, an$sup, 2)
        ),
        stringsAsFactors = FALSE
      )
      names(df) <- c(tr("Resumo", "Summary"), tr("Valor", "Value"))

      shiny::tagList(
        shiny::p(
          class = "small text-muted mb-2",
          tr(
            "Mudança de peso (final − inicial, em libras) de 29 meninas na terapia cognitivo-comportamental (Everitt; x̄ = 3,017, que o livro imprime como 3,01). O intervalo abaixo acompanha o controle γ da barra lateral:",
            "Weight change (final − initial, in lb) for 29 girls in cognitive behavioral therapy (Everitt; x̄ = 3.017, which the textbook prints as 3.01). The interval below follows the γ slider in the sidebar:"
          )
        ),
        tabela_html(df, c("", "num")),
        shiny::p(
          class = "small text-muted mt-2 mb-0",
          if (inclui_zero) {
            sprintf(
              tr(
                "Com γ = %s, o intervalo inclui 0 lb: nesse nível de exigência, um ganho médio nulo continua plausível (Agresti e Finlay, p. 122).",
                "At γ = %s, the interval includes 0 lb: at this confidence requirement, zero mean weight gain remains plausible (Agresti and Finlay, p. 122)."
              ),
              fmt_pct(input$gama_ic, 0)
            )
          } else {
            sprintf(
              tr(
                "Com γ = %s, todo o intervalo fica acima de 0 lb, sugerindo ganho médio positivo (suba γ para 99%% para ver o 0 entrar).",
                "At γ = %s, the entire interval lies above 0 lb, suggesting positive mean weight gain (raise γ to 99%% to see 0 enter)."
              ),
              fmt_pct(input$gama_ic, 0)
            )
          }
        )
      )
    })
  })
}
