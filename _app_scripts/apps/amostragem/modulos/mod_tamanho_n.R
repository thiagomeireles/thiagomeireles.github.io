# =============================================================================
# Script:  mod_tamanho_n.R (Aba 3: Tamanho de amostra)
# Autor:  Thiago Meireles
# Atualizado: 2026-11-30
#
# Entrada:
#   - Exemplo dos livros ou parâmetros livres (média ou proporção, confiança γ,
#     margem ε, σ ou p esperado e população finita N)
# Saída:
#   - Cálculo exato de n (arredondado para cima), comparação com p = 0,50 para
#     proporções e curva n × margem de erro ε
# =============================================================================

mod_tamanho_n_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 340,
      shiny::selectInput(
        ns("preset_n"),
        tr("Cenário de partida", "Starting scenario"),
        choices = rotulos_presets_n(),
        selected = "bussab_10_13"
      ),
      shiny::uiOutput(ns("nota_preset")),
      shiny::radioButtons(
        ns("tipo_param"),
        tr("Parâmetro-alvo", "Target parameter"),
        choices = stats::setNames(
          c("media", "proporcao"),
          c(tr("Média (μ)", "Mean (μ)"), tr("Proporção (p ou π)", "Proportion (p or π)"))
        ),
        selected = "media",
        inline = TRUE
      ),
      shiny::sliderInput(
        ns("gama"),
        tr("Nível de confiança γ", "Confidence level γ"),
        min = 0.80, max = 0.99, value = 0.95, step = 0.01
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] === 'media'", ns("tipo_param")),
        shiny::sliderInput(
          ns("eps_media"),
          tr("Margem de erro ε (na escala de X)", "Margin of error ε (in X units)"),
          min = 0.10, max = 2.00, value = 0.50, step = 0.05
        ),
        shiny::sliderInput(
          ns("sigma_val"),
          tr("Desvio padrão σ (piloto ou histórico)", "Standard deviation σ (pilot or prior)"),
          min = 0.5, max = 20.0, value = 4.0, step = 0.25
        )
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] === 'proporcao'", ns("tipo_param")),
        shiny::sliderInput(
          ns("eps_prop"),
          tr("Margem de erro ε (em proporção)", "Margin of error ε (as proportion)"),
          min = 0.01, max = 0.15, value = 0.03, step = 0.005
        ),
        shiny::sliderInput(
          ns("p_val"),
          tr("Proporção esperada p (0,50 = conservador)", "Expected proportion p (0.50 = conservative)"),
          min = 0.05, max = 0.95, value = 0.50, step = 0.05
        )
      ),
      shiny::numericInput(
        ns("pop_finita"),
        tr("População finita N (0 = infinita)", "Finite population N (0 = infinite)"),
        value = 0, min = 0, step = 100
      )
    ),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header(tr(
          "Tamanho de amostra necessário vs. margem de erro ε",
          "Required sample size vs. margin of error ε"
        )),
        bslib::card_body(shiny::plotOutput(ns("grafico_n"), height = "350px"))
      ),
      bslib::card(
        bslib::card_header(tr(
          "Dimensionamento de n",
          "Sample size calculation"
        )),
        bslib::card_body(
          shiny::uiOutput(ns("tabela_n")),
          shiny::hr(),
          shiny::p(
            class = "mb-0 small",
            tr(
              "Como ε entra ao quadrado no denominador, reduzir a margem de erro pela metade quadruplica n. Arredonde sempre para o inteiro superior para garantir erro máximo ≤ ε.",
              "Because ε enters squared in the denominator, halving the margin of error quadruples n. Always round up to the next integer to guarantee maximum error ≤ ε."
            )
          )
        )
      )
    ),
    bslib::layout_columns(
      col_widths = c(6, 6),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(
          shiny::p(tr(
            "Dimensionar a amostra consiste em inverter a tolerância probabilística P(|X̄ − μ| ≤ ε) ≥ γ usando a aproximação normal do Teorema Limite Central (Morettin e Bussab, seção 10.11, eq. 10.5; Agresti e Finlay, seção 5.4). Para uma média sob AAS, igualar z_γ · σ / √n = ε produz n = σ² z_γ² / ε² (eq. 10.6); para uma proporção, substituir σ² por p(1 − p) resulta em n = z_γ² p(1 − p) / ε² (eq. 10.7).",
            "Sizing a sample inverts the probabilistic tolerance P(|X̄ − μ| ≤ ε) ≥ γ via the Central Limit Theorem normal approximation (Morettin & Bussab, section 10.11, eq. 10.5; Agresti & Finlay, section 5.4). For a mean under SRS, setting z_γ · σ / √n = ε gives n = σ² z_γ² / ε² (eq. 10.6); for a proportion, replacing σ² with p(1 − p) gives n = z_γ² p(1 − p) / ε² (eq. 10.7)."
          )),
          shiny::p(tr(
            "Como o produto p(1 − p) atinge máximo global 1/4 em p = 0,50, usar p = 0,50 (eq. 10.8) garante a margem ε para qualquer valor verdadeiro de p, embora exija amostra maior quando sabemos de antemão que p está longe de 0,50 (Morettin e Bussab, Problemas 10.19–10.20; Agresti e Finlay, Ex. 5.6). Em populações pequenas N sem reposição, incorporar o FPC reduz a exigência para n ≥ n₀ N / (N − 1 + n₀), com σ² de divisor N (derivada do Problema 10.36 de Morettin e Bussab; equivale a n₀/(1 + n₀/N) quando n₀ usa S² de divisor N − 1, Bolfarine e Bussab, seção 3.3).",
            "Because p(1 − p) attains its global maximum 1/4 at p = 0.50, plugging in p = 0.50 (eq. 10.8) guarantees margin ε for any true p, though it requires a larger sample when prior bounds place p away from 0.50 (Morettin & Bussab, Problems 10.19–10.20; Agresti & Finlay, Ex. 5.6). In small finite populations N without replacement, applying the FPC lowers the requirement to n ≥ n₀ N / (N − 1 + n₀), with σ² using divisor N (derived from Morettin & Bussab, Problem 10.36; it equals n₀/(1 + n₀/N) when n₀ uses S² with divisor N − 1, Bolfarine & Bussab, section 3.3)."
          )),
          shiny::p(
            class = "mb-0",
            shiny::strong(tr("Experimente:", "Try this:")),
            tr(
              " selecione o Ex. 10.13 (n = 246) e depois corte ε de 0,50 para 0,25: o tamanho salta para 984 (quatro vezes maior). Em seguida, abra o Ex. 10.14 (p = 0,60, ε = 0,03) e compare a curva contínua com a tracejada cinza de p = 0,50.",
              " select Ex. 10.13 (n = 246) and then halve ε from 0.50 to 0.25: required n jumps to 984 (four times larger). Next, open Ex. 10.14 (p = 0.60, ε = 0.03) and compare the solid curve against the dashed gray conservative curve for p = 0.50."
            )
          )
        )
      ),
      cartao_cuidados(
        tr("Cuidados", "Watch out"),
        stats::setNames(
          list(
            tr(
              "na estimativa da média, σ é desconhecido antes da coleta. Estima-se σ por estudo piloto ou pesquisas anteriores (Morettin e Bussab, seção 10.11) ou dividindo a amplitude esperada por 6, sob distribuição aproximadamente normal (Agresti e Finlay, Ex. 5.7, p. 127); dividir por 4 é a opção mais cautelosa.",
              "when sizing for a mean, σ is unknown before fieldwork. It is estimated from a pilot study or past surveys (Morettin & Bussab, section 10.11) or by dividing the plausible range by 6 under an approximately normal distribution (Agresti & Finlay, Ex. 5.7, p. 127); dividing by 4 is the more cautious choice."
            ),
            tr(
              "as fórmulas acima valem para AAS e amostragem sistemática; conglomerados e multiestágio costumam exigir n maior, e a não resposta reduz a probabilidade real de atingir a margem pretendida (Agresti e Finlay, seção 5.4, pp. 127-128). Na prática, multiplica-se n pelo DEFF esperado (Lohr, seção 7.5) e divide-se pela taxa esperada de resposta.",
              "these formulas hold for SRS and systematic sampling; cluster and multistage designs usually need a larger n, and nonresponse lowers the actual probability of reaching the target margin (Agresti & Finlay, section 5.4, pp. 127-128). In practice, n is multiplied by the expected DEFF (Lohr, section 7.5) and divided by the expected response rate."
            ),
            tr(
              "quando p é muito próximo de 0 ou 1 e n resulta pequeno, a aproximação normal falha. A regra prática pede ao menos 15 observações em cada categoria, isto é, np ≥ 15 e n(1 − p) ≥ 15 (Agresti e Finlay, seção 5.2, pp. 115-116, e seção 5.4, pp. 128-129); fora disso, o livro recomenda somar 2 casos a cada categoria ou usar intervalos de escore.",
              "when p is very close to 0 or 1 and n comes out small, the normal approximation breaks down. The rule of thumb asks for at least 15 observations in each category, i.e., np ≥ 15 and n(1 − p) ≥ 15 (Agresti & Finlay, section 5.2, pp. 115-116, and section 5.4, pp. 128-129); otherwise the book recommends adding 2 cases to each category or using score intervals."
            )
          ),
          c(
            tr("De onde vem σ antes da pesquisa", "Where σ comes from beforehand"),
            tr("Ajuste por DEFF e não resposta", "Adjusting for DEFF and nonresponse"),
            tr("Validade da aproximação normal", "Validity of the normal approximation")
          )
        )
      )
    )
  )
}

mod_tamanho_n_server <- function(id, modo) {
  shiny::moduleServer(id, function(input, output, session) {
    aplicar_preset <- function(caso) {
      if (identical(caso, "livre")) return(invisible(NULL))
      pr <- parametros_preset_n(caso)
      shiny::updateRadioButtons(session, "tipo_param", selected = pr$tipo)
      shiny::updateSliderInput(session, "gama", value = pr$gama)
      shiny::updateSliderInput(session, "eps_media", value = pr$eps_media)
      shiny::updateSliderInput(session, "eps_prop", value = pr$eps_prop)
      shiny::updateSliderInput(session, "sigma_val", value = pr$sigma)
      shiny::updateSliderInput(session, "p_val", value = pr$p_esp)
      shiny::updateNumericInput(session, "pop_finita", value = pr$pop_finita)
    }

    # Os valores iniciais da UI já são os do Ex. 10.13
    shiny::observeEvent(input$preset_n, ignoreInit = TRUE, {
      shiny::req(input$preset_n)
      aplicar_preset(input$preset_n)
    })

    shiny::observeEvent(input$restaurar_preset, {
      shiny::req(input$preset_n)
      aplicar_preset(input$preset_n)
    })

    # A nota do livro só vale enquanto os controles seguem os valores do exemplo
    preset_intacto <- function(pr) {
      eps_ok <- if (identical(pr$tipo, "media")) {
        isTRUE(abs(input$eps_media - pr$eps_media) < 1e-6) && isTRUE(abs(input$sigma_val - pr$sigma) < 1e-6)
      } else {
        isTRUE(abs(input$eps_prop - pr$eps_prop) < 1e-6) && isTRUE(abs(input$p_val - pr$p_esp) < 1e-6)
      }
      identical(input$tipo_param, pr$tipo) &&
        isTRUE(abs(input$gama - pr$gama) < 1e-6) &&
        isTRUE(input$pop_finita == pr$pop_finita) &&
        eps_ok
    }

    output$nota_preset <- shiny::renderUI({
      shiny::req(input$preset_n)
      if (identical(input$preset_n, "livre")) return(NULL)
      pr <- parametros_preset_n(input$preset_n)
      if (!preset_intacto(pr)) {
        return(shiny::p(
          class = "small text-muted mb-2",
          tr(
            "Parâmetros alterados: a nota do exemplo do livro não vale mais. ",
            "Parameters changed: the textbook note no longer applies. "
          ),
          shiny::actionLink(session$ns("restaurar_preset"), tr("Restaurar exemplo", "Restore example"))
        ))
      }
      shiny::p(class = "small text-muted mb-2", pr$nota)
    })

    eps_atual <- shiny::reactive({
      shiny::req(input$tipo_param)
      val <- if (identical(input$tipo_param, "media")) input$eps_media else input$eps_prop
      shiny::req(is.finite(val), val > 0)
      val
    })

    pop_alvo <- shiny::reactive({
      if (!is.null(input$pop_finita) && is.finite(input$pop_finita) && input$pop_finita > 1) {
        input$pop_finita
      } else {
        Inf
      }
    })

    res <- shiny::reactive({
      shiny::req(is.finite(input$gama), is.finite(input$sigma_val), is.finite(input$p_val))
      calcular_n_amostra(
        tipo = input$tipo_param,
        gama = input$gama,
        eps = eps_atual(),
        sigma = input$sigma_val,
        p_esp = input$p_val,
        pop_n = pop_alvo()
      )
    })

    output$grafico_n <- shiny::renderPlot({
      r <- res()
      p <- paleta_modo(modo())
      eps_pt <- eps_atual()
      pop_n <- pop_alvo()
      eh_prop <- identical(input$tipo_param, "proporcao")

      min_eps <- if (eh_prop) max(0.008, eps_pt * 0.45) else max(0.08, eps_pt * 0.45)
      max_eps <- eps_pt * 2.0
      eps_seq <- seq(min_eps, max_eps, length.out = 70L)

      ns_seq <- purrr::map_dbl(
        eps_seq,
        \(e) calcular_n_amostra(input$tipo_param, input$gama, e, input$sigma_val, input$p_val, pop_n)$n_fin
      )
      df <- data.frame(eps = eps_seq, n = ns_seq)

      graf <- ggplot2::ggplot(df, ggplot2::aes(x = eps, y = n))

      if (eh_prop && abs(input$p_val - 0.5) > 1e-6) {
        ns_cons <- purrr::map_dbl(
          eps_seq,
          \(e) calcular_n_amostra("proporcao", input$gama, e, input$sigma_val, 0.5, pop_n)$n_fin
        )
        df_cons <- data.frame(eps = eps_seq, n = ns_cons)
        graf <- graf +
          ggplot2::geom_line(data = df_cons, ggplot2::aes(x = eps, y = n), colour = p$secundario, linetype = "dashed", linewidth = 0.9)
      }

      subtitulo <- if (eh_prop && abs(input$p_val - 0.5) > 1e-6) {
        sprintf(
          tr("Tracejada cinza: valor conservador p = 0,50 (n = %s)", "Dashed gray: conservative p = 0.50 (n = %s)"),
          fmt_num(r$n_fin_cons, 0)
        )
      } else if (is.finite(pop_n)) {
        sprintf(
          tr("Com correção para população finita N = %s (sem FPC: n = %s)", "With finite population correction N = %s (without FPC: n = %s)"),
          fmt_num(pop_n, 0), fmt_num(r$n_inf, 0)
        )
      } else {
        sprintf(
          tr("Confiança γ = %s (z_γ = %s)", "Confidence γ = %s (z_γ = %s)"),
          fmt_pct(input$gama, 0), fmt_num(r$z, 4)
        )
      }

      graf +
        ggplot2::geom_line(colour = paleta_modo(modo())$destaque, linewidth = 1.15) +
        ggplot2::geom_point(
          data = data.frame(eps = eps_pt, n = r$n_fin),
          ggplot2::aes(x = eps, y = n),
          colour = paleta_modo(modo())$referencia,
          size = 3.4
        ) +
        ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
        ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
        ggplot2::labs(
          title = sprintf(
            tr("Ponto escolhido: ε = %s → n = %s", "Chosen point: ε = %s → n = %s"),
            fmt_num(eps_pt, if (eh_prop) 3 else 2),
            fmt_num(r$n_fin, 0)
          ),
          subtitle = subtitulo,
          x = tr("Margem de erro ε", "Margin of error ε"),
          y = tr("Tamanho da amostra n", "Sample size n")
        ) +
        tema_grafico(modo())
    })

    output$tabela_n <- shiny::renderUI({
      r <- res()
      eh_prop <- identical(input$tipo_param, "proporcao")

      itens <- c(
        tr("Quantil normal z_γ", "Normal quantile z_γ"),
        tr("n₀ contínuo (sem arredondar)", "Continuous n₀ (unrounded)"),
        tr("n (população infinita, arred. ↑)", "n (infinite population, rounded ↑)"),
        tr("n final (com FPC se N > 1)", "Final n (with FPC if N > 1)")
      )
      valores <- c(
        fmt_num(r$z, 4),
        fmt_num(r$n0, 2),
        fmt_num(r$n_inf, 0),
        fmt_num(r$n_fin, 0)
      )

      if (eh_prop) {
        itens <- c(itens, tr("n conservador (p = 0,50)", "Conservative n (p = 0.50)"))
        valores <- c(valores, fmt_num(r$n_fin_cons, 0))
      }

      df <- data.frame(Item = itens, Valor = valores, stringsAsFactors = FALSE)
      names(df) <- c(tr("Medida", "Quantity"), tr("Valor", "Value"))
      tabela_html(df, c("", "num"))
    })
  })
}
