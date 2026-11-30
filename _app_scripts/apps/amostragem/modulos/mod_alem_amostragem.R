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
#     pós-estratificado por X (Gelman et al., Cap. 8)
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
          "Viés, erro quadrático médio e taxa de resposta",
          "Bias, root mean squared error, and response rate"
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
            "Gelman et al. (cap. 8, seções 8.1 e 8.2, eq. 8.1) tratam amostragem e não resposta no mesmo arcabouço: escreve-se a população completa como y = (y_obs, y_mis) e modela-se o indicador de inclusão I junto com as covariáveis de desenho X. O mecanismo de coleta é ignorável — isto é, p(ω | X, y_obs, I) = p(ω | X, y_obs) (eq. 8.3) — quando I depende apenas de X e y_obs (condição MAR) e os parâmetros de inclusão φ são distintos de ω.",
            "Gelman et al. (ch. 8, sections 8.1 and 8.2, eq. 8.1) unify sampling and nonresponse in one framework: write complete data as y = (y_obs, y_mis) and model the inclusion indicator I alongside design covariates X. Collection is ignorable — meaning p(ω | X, y_obs, I) = p(ω | X, y_obs) (eq. 8.3) — when I depends only on X and y_obs (MAR) and inclusion parameters φ are distinct from ω."
          )),
          shiny::p(tr(
            "Essa condição esclarece quando ajustar por X resolve o problema. Se o grupo G2 (média 60) responde menos, mas dentro de cada grupo a recusa independe de Y (MAR), a média bruta ȳ_obs subestima μ porque ignora X; no entanto, condicionar em X e pós-estratificar por ȳ_pos = (N₁/N)ȳ₁ + (N₂/N)ȳ₂ (seção 8.3, eq. 8.7) elimina o viés. Por outro lado, se quem tem Y > 55 recusa justamente por ter Y alto (não ignorável, seção 8.7), nem pós-estratificar em X nem aumentar n corrigem o deslocamento.",
            "This condition clarifies when adjusting for X solves the problem. If group G2 (mean 60) responds less often, yet within each group refusal is unrelated to Y (MAR), the raw mean ȳ_obs underestimates μ because it ignores X; however, conditioning on X and post-stratifying via ȳ_post = (N₁/N)ȳ₁ + (N₂/N)ȳ₂ (section 8.3, eq. 8.7) removes the bias. Conversely, if units with Y > 55 refuse precisely because Y is high (nonignorable, section 8.7), neither post-stratifying on X nor increasing n removes the shift."
          )),
          shiny::p(
            class = "mb-0",
            shiny::strong(tr("Experimente:", "Try this:")),
            tr(
              " no modo não ignorável, suba n de 60 para 600: as curvas vermelha e laranja ficam mais estreitas, concentrando-se com falsa precisão em um valor abaixo de μ = 50. Depois troque para \"Ignorável dado X (MAR)\" e veja a curva laranja (pós-estratificada) voltar a centrar em μ = 50.",
              " in nonignorable mode, raise n from 60 to 600: both the red and amber curves narrow around a value below μ = 50, projecting false precision. Then switch to \"Ignorable given X (MAR)\" and watch the amber post-stratified curve recenter right on μ = 50."
            )
          )
        )
      ),
      cartao_cuidados(
        tr("Cuidados", "Watch out"),
        stats::setNames(
          list(
            tr(
              "amostra gigantesca não protege contra viés de seleção ou de não resposta: em 1936, a revista Literary Digest ouviu mais de 2 milhões de leitores de um cadastro enviesado de 10 milhões e errou feio a eleição presidencial que George Gallup acertou com uma amostra probabilística muito menor (Agresti e Finlay, seção 2.3; Morettin e Bussab, seção 10.4).",
              "massive sample size offers zero protection against selection or nonresponse bias: in 1936, the Literary Digest polled over 2 million respondents from a biased 10-million frame and badly missed the presidential election that George Gallup called with a far smaller probability sample (Agresti & Finlay, section 2.3; Morettin & Bussab, section 10.4)."
            ),
            tr(
              "taxas de não resposta acima de ~20% já exigem atenção redobrada (Agresti e Finlay, seção 2.3), e amostras de resposta voluntária — em que o próprio indivíduo decide participar — violam a ignorabilidade na origem.",
              "nonresponse rates exceeding roughly 20% already warrant serious scrutiny (Agresti & Finlay, section 2.3), and volunteer samples — where individuals self-select into the study — violate ignorability from the outset."
            ),
            tr(
              "quando o mecanismo é não ignorável, corrigir o viés exige informação externa (como subamostragem intensiva de não respondentes) ou especificar explicitamente um modelo p(I | X, Y, φ) sujeito a análise de sensibilidade (Gelman et al., seção 8.7).",
              "under a nonignorable mechanism, bias correction requires external information (such as intensive follow-up subsampling of nonrespondents) or explicitly modeling p(I | X, Y, φ) alongside sensitivity analysis (Gelman et al., section 8.7)."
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
          tr("Pós-estratificada (eq. 8.7)", "Post-stratified (eq. 8.7)")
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
          "Aqui p(I = 1 | X, Y) depende do próprio Y não observado: dentro de G1 e também dentro de G2 faltam os valores acima de 55. Por isso, reponderar pelos tamanhos dos grupos G1 e G2 corrige só uma parte da perda e deixa um viés estrutural que não desaparece quando n cresce.",
          "Here p(I = 1 | X, Y) depends on unobserved Y itself: values above 55 are disproportionately missing inside both G1 and G2. Reweighting by group shares therefore removes only part of the distortion, leaving a structural bias that does not vanish as n grows."
        )
      } else {
        tr(
          "Aqui p(I = 1 | X, Y) = p(I = 1 | X): o grupo G2 responde menos, mas quem responde dentro de G2 representa fielmente o grupo. Condicionar em X torna a coleta ignorável, e a pós-estratificação zera o viés (ao custo de erro padrão maior pela amostra efetiva menor em G2).",
          "Here p(I = 1 | X, Y) = p(I = 1 | X): group G2 responds less often, yet respondents within G2 remain representative of G2. Conditioning on X makes collection ignorable, so post-stratification eliminates the bias (at the cost of a slightly larger SE from fewer respondents in G2)."
        )
      }
      shiny::p(class = "mb-0 small", msg)
    })
  })
}
