# =============================================================================
# Script:  mod_alem_amostragem.R (Para ir além: coleta e ignorabilidade)
# Autor:  Thiago Meireles
# Atualizado: 2026-11-30
#
# Entrada:
#   - Mecanismo de não resposta (ignorável dado X vs. não ignorável em Y),
#     tamanho amostral inicial n, intensidade da perda e botão de simulação
# Saída:
#   - Comparação de AAS completa, média bruta dos respondentes e estimador
#     pós-estratificado por X (Gelman et al., seções 8.2–8.3 e 18.1)
# =============================================================================

mod_alem_amostragem_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 340,
      shiny::selectInput(
        ns("mecanismo"),
        tr("Mecanismo de não resposta", "Nonresponse mechanism"),
        choices = stats::setNames(
          c("mnar", "mar"),
          c(
            tr(
              "Não ignorável: recusa depende do próprio Y (Y > 55)",
              "Nonignorable: refusal depends on Y itself (Y > 55)"
            ),
            tr(
              "Ignorável dado X (MAR): recusa depende só do grupo G2",
              "Ignorable given X (MAR): refusal depends only on group G2"
            )
          )
        ),
        selected = "mnar"
      ),
      shiny::sliderInput(
        ns("n_nr"),
        tr("Tamanho da amostra inicial n", "Initial sample size n"),
        min = 60, max = 600, value = 300, step = 60, sep = sep_milhar()
      ),
      shiny::sliderInput(
        ns("vies_nr"),
        tr("Probabilidade de recusa no subgrupo afetado", "Refusal probability in affected subgroup"),
        min = 0.10, max = 0.85, value = 0.65, step = 0.05
      ),
      shiny::p(
        class = "small text-muted",
        tr(
          "População de N = 2.000 dividida em dois grupos observados X: G1 (média 40) e G2 (média 60), com parâmetro global μ = 50.",
          "Population of N = 2,000 split into two observed groups X: G1 (mean 40) and G2 (mean 60), with overall parameter μ = 50."
        )
      ),
      shiny::actionButton(
        ns("sim_nr"),
        tr("Simular 300 pesquisas", "Simulate 300 surveys"),
        class = "btn-sm btn-primary mt-1"
      )
    ),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header(tr(
          "Média bruta vs. pós-estratificação por X (Gelman et al., Cap. 8)",
          "Raw respondent mean vs. post-stratification on X (Gelman et al., Ch. 8)"
        )),
        bslib::card_body(shiny::plotOutput(ns("grafico_nr"), height = "350px"))
      ),
      bslib::card(
        bslib::card_header(tr(
          "Viés e raiz do erro quadrático médio (REQM)",
          "Bias and root mean squared error (RMSE)"
        )),
        bslib::card_body(
          shiny::uiOutput(ns("tabela_nr")),
          shiny::hr(),
          shiny::uiOutput(ns("diagnostico_nr"))
        )
      )
    ),
    bslib::layout_columns(
      col_widths = c(6, 6),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(
          shiny::p(tr(
            "Gelman et al. (cap. 8, seção 8.2, pp. 199–200, eq. 8.1) tratam amostragem e não resposta no mesmo arcabouço: escreve-se a população completa como y = (y_obs, y_mis) e modela-se o indicador de inclusão I junto com as covariáveis de desenho X. O mecanismo de coleta é ignorável quando p(θ | X, y_obs, I) = p(θ | X, y_obs), isto é, quando a posteriori que ignora I (eq. 8.3) coincide com a completa (eq. 8.2). Para isso bastam duas condições: I depende apenas de X e y_obs (MAR), e os parâmetros de inclusão φ são distintos de θ.",
            "Gelman et al. (ch. 8, section 8.2, pp. 199–200, eq. 8.1) treat sampling and nonresponse in one framework: write the complete data as y = (y_obs, y_mis) and model the inclusion indicator I together with the design covariates X. Collection is ignorable when p(θ | X, y_obs, I) = p(θ | X, y_obs), that is, when the posterior that ignores I (eq. 8.3) matches the full one (eq. 8.2). Two conditions suffice: I depends only on X and y_obs (MAR), and the inclusion parameters φ are distinct from θ."
          )),
          shiny::p(tr(
            "Essa condição diz quando ajustar por X resolve o problema. Se o grupo G2 (média 60) responde menos, mas dentro de cada grupo a recusa independe de Y, a média bruta ȳ_obs subestima μ porque ignora X. Condicionar em X e pós-estratificar por ȳ_pos = (N₁/N)ȳ₁ + (N₂/N)ȳ₂ (seção 8.3, p. 207) elimina o viés. Já se quem tem Y > 55 recusa justamente por ter Y alto (mecanismo não ignorável; seção 8.2, pp. 203–205), pós-estratificar em X reduz o viés só em parte, e aumentar n não o reduz: apenas estreita a distribuição em torno do valor errado.",
            "This condition tells when adjusting for X solves the problem. If group G2 (mean 60) responds less often, yet within each group refusal is unrelated to Y, the raw mean ȳ_obs underestimates μ because it ignores X. Conditioning on X and post-stratifying via ȳ_post = (N₁/N)ȳ₁ + (N₂/N)ȳ₂ (section 8.3, p. 207) removes the bias. If instead units with Y > 55 refuse precisely because Y is high (a nonignorable mechanism; section 8.2, pp. 203–205), post-stratifying on X only partly reduces the bias, and increasing n does not reduce it at all: it merely narrows the distribution around the wrong value."
          )),
          shiny::p(
            class = "mb-0",
            shiny::strong(tr("Experimente:", "Try this:")),
            tr(
              " no modo não ignorável, suba n de 60 para 600: as curvas vermelha e laranja ficam mais estreitas, concentrando-se com falsa precisão em um valor abaixo de μ = 50. Depois troque para \"Ignorável dado X (MAR)\" e veja a curva laranja (pós-estratificada) voltar a centrar em μ = 50.",
              " in nonignorable mode, raise n from 60 to 600: both the red and orange curves narrow around a value below μ = 50, projecting false precision. Then switch to \"Ignorable given X (MAR)\" and watch the orange post-stratified curve recenter right on μ = 50."
            )
          )
        )
      ),
      cartao_cuidados(
        tr("Cuidados", "Watch out"),
        stats::setNames(
          list(
            tr(
              "amostra gigantesca não protege contra viés de seleção ou de não resposta. Em 1936, a revista Literary Digest enviou mais de 10 milhões de questionários a um segmento relativamente rico (donos de carro ou telefone); menos de 25% voltaram, e a revista previu vitória folgada de Landon. George Gallup, com amostra muito menor, previu a vitória de Roosevelt (Agresti e Finlay, seção 2.3, pp. 19-20; sobre viés de seleção em geral, Morettin e Bussab, seção 10.4).",
              "a huge sample offers no protection against selection or nonresponse bias. In 1936, the Literary Digest mailed over 10 million questionnaires to a relatively wealthy segment (car or telephone owners); fewer than 25% were returned, and the magazine predicted a Landon landslide. George Gallup, with a far smaller sample, predicted Roosevelt's win (Agresti & Finlay, section 2.3, pp. 19-20; on selection bias in general, Morettin & Bussab, section 10.4)."
            ),
            tr(
              "com não resposta substancial, digamos acima de 20%, os resultados ficam questionáveis mesmo com amostra aleatória (Agresti e Finlay, seção 2.3, pp. 20-21). Amostras de resposta voluntária, em que o próprio indivíduo decide participar, violam a ignorabilidade já na origem.",
              "with substantial nonresponse, say over 20%, results are questionable even under random sampling (Agresti & Finlay, section 2.3, pp. 20-21). Volunteer samples, in which individuals decide for themselves to take part, violate ignorability from the outset."
            ),
            tr(
              "quando o mecanismo é não ignorável, corrigir o viés exige informação externa, como a subamostragem intensiva de não respondentes em duas fases (Hansen e Hurwitz, 1946; Lohr, seção 8.3), ou um modelo explícito p(I | X, Y, φ) com análise de sensibilidade (Gelman et al., seções 8.2 e 18.1; censura e truncamento, seção 8.7, são casos particulares).",
              "under a nonignorable mechanism, correcting the bias requires external information, such as two-phase follow-up subsampling of nonrespondents (Hansen & Hurwitz, 1946; Lohr, section 8.3), or an explicit model p(I | X, Y, φ) with sensitivity analysis (Gelman et al., sections 8.2 and 18.1; censoring and truncation, section 8.7, are special cases)."
            )
          ),
          c(
            tr("Amostra grande não corrige seleção", "Big n never fixes selection bias"),
            tr("Alerta em não resposta e voluntários", "Nonresponse thresholds and volunteers"),
            tr("O que fazer sem ignorabilidade", "Remedies when ignorability fails")
          )
        )
      )
    )
  )
}

mod_alem_amostragem_server <- function(id, modo) {
  shiny::moduleServer(id, function(input, output, session) {
    sim <- shiny::reactive({
      input$sim_nr
      shiny::req(input$mecanismo, is.finite(input$n_nr), is.finite(input$vies_nr))
      simular_coleta_ignorabilidade(input$mecanismo, input$n_nr, input$vies_nr, 300L)
    })

    output$grafico_nr <- shiny::renderPlot({
      s <- sim()
      p <- paleta_modo(modo())
      rot <- c(
        tr("AAS completa", "Full SRS"),
        tr("Respondentes (média bruta)", "Respondents (raw mean)"),
        tr("Pós-estratificada por X", "Post-stratified on X")
      )
      df <- data.frame(
        media = c(s$medias_aas, s$medias_bruta, s$medias_pos),
        estimador = factor(rep(rot, each = length(s$medias_aas)), levels = rot),
        stringsAsFactors = FALSE
      )

      ggplot2::ggplot(df, ggplot2::aes(x = media, fill = estimador, colour = estimador)) +
        ggplot2::geom_density(alpha = 0.26, linewidth = 0.95) +
        ggplot2::geom_vline(xintercept = s$mu, colour = p$linha, linetype = "dashed", linewidth = 0.9) +
        ggplot2::scale_fill_manual(values = c(cores_app$destaque, cores_app$referencia, "#f59f00")) +
        ggplot2::scale_colour_manual(values = c(cores_app$destaque, cores_app$referencia, "#f59f00")) +
        ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
        ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
        ggplot2::labs(
          title = if (identical(s$mecanismo, "mnar")) {
            tr("Não ignorável (depende de Y): nem pós-estratificar elimina o viés", "Nonignorable (depends on Y): even post-stratification remains biased")
          } else {
            tr("Ignorável dado X (MAR): pós-estratificar por X recupera μ", "Ignorable given X (MAR): post-stratifying on X recovers μ")
          },
          subtitle = sprintf(
            tr("Taxa média de resposta: %s | Linha tracejada: μ = %s", "Mean response rate: %s | Dashed line: μ = %s"),
            fmt_pct(s$taxa_media_resp, 1), fmt_num(s$mu, 2)
          ),
          x = "X̄", y = tr("Densidade", "Density"), fill = NULL, colour = NULL
        ) +
        tema_grafico(modo()) +
        ggplot2::theme(legend.position = "top")
    })

    output$tabela_nr <- shiny::renderUI({
      s <- sim()
      calc_lin <- function(v) {
        vies <- mean(v) - s$mu
        reqm <- sqrt(mean((v - s$mu)^2))
        c(fmt_num(mean(v), 2), fmt_num(vies, 2), fmt_num(reqm, 2))
      }
      m_aas <- calc_lin(s$medias_aas)
      m_bru <- calc_lin(s$medias_bruta)
      m_pos <- calc_lin(s$medias_pos)

      df <- data.frame(
        Estimador = c(
          tr("AAS completa (sem perda)", "Full SRS (no loss)"),
          tr("Média bruta (ȳ_obs)", "Raw mean (ȳ_obs)"),
          tr("Pós-estratificada (pesos N_j/N)", "Post-stratified (N_j/N weights)")
        ),
        Media = c(m_aas[1], m_bru[1], m_pos[1]),
        Vies = c(m_aas[2], m_bru[2], m_pos[2]),
        REQM = c(m_aas[3], m_bru[3], m_pos[3]),
        stringsAsFactors = FALSE
      )
      names(df) <- c(
        tr("Estimador", "Estimator"),
        tr("Média", "Mean"),
        tr("Viés", "Bias"),
        tr("REQM", "RMSE")
      )
      tabela_html(df, c("", "num", "num", "num"))
    })

    output$diagnostico_nr <- shiny::renderUI({
      s <- sim()
      msg <- if (identical(s$mecanismo, "mnar")) {
        tr(
          "Aqui p(I = 1 | X, Y) depende do próprio Y não observado: dentro de G1 e também dentro de G2 faltam sobretudo os valores acima de 55. Por isso, reponderar pelos tamanhos de G1 e G2 corrige só uma parte da perda e deixa um viés que não desaparece quando n cresce.",
          "Here p(I = 1 | X, Y) depends on unobserved Y itself: values above 55 are disproportionately missing inside both G1 and G2. Reweighting by group shares therefore removes only part of the distortion, leaving a structural bias that does not vanish as n grows."
        )
      } else {
        tr(
          "Aqui p(I = 1 | X, Y) = p(I = 1 | X): o grupo G2 responde menos, mas quem responde dentro de G2 representa o grupo. É o caso que Gelman et al. chamam de fortemente ignorável (seção 8.2, p. 203): condicionar em X basta, e a pós-estratificação zera o viés, ao custo de um erro padrão um pouco maior pela amostra menor em G2.",
          "Here p(I = 1 | X, Y) = p(I = 1 | X): group G2 responds less often, yet respondents within G2 represent G2. Gelman et al. call this strongly ignorable (section 8.2, p. 203): conditioning on X is enough, and post-stratification removes the bias, at the cost of a slightly larger SE from fewer respondents in G2."
        )
      }
      shiny::p(class = "mb-0 small", msg)
    })
  })
}
