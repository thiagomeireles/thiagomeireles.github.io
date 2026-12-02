# =============================================================================
# Script:  mod_desenhos.R (Aba 2: Desenhos amostrais)
# Autor:  Thiago Meireles
# Atualizado: 2026-11-30
#
# Entrada:
#   - Estrutura da população (N = 720), tamanho total da amostra n e botão de
#     nova simulação
# Saída:
#   - Comparação de AAS, sistemática, estratificada e conglomerados com mesmo n:
#     boxplot de 400 sorteios simulados, erro padrão e efeito de desenho (DEFF)
#     exatos e n efetivo (sempre ≤ N)
# =============================================================================

mod_desenhos_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 330,
      shiny::selectInput(
        ns("estrutura"),
        tr("Estrutura da população (N = 720)", "Population structure (N = 720)"),
        choices = rotulos_estrutura_desenhos(),
        selected = "padrao"
      ),
      shiny::sliderInput(
        ns("n_tot"),
        tr("Tamanho total da amostra n", "Total sample size n"),
        min = 60, max = 240, value = 120, step = 60, sep = sep_milhar()
      ),
      shiny::p(
        class = "small text-muted",
        tr(
          "Os quatro desenhos sorteiam exatamente o mesmo n em uma população com 3 estratos de 240 unidades e 48 conglomerados de 15 unidades. A sistemática percorre um cadastro em ordem arbitrária, exceto no cenário com ciclo periódico.",
          "All four designs draw the exact same n from a population with 3 strata of 240 units and 48 clusters of 15 units. Systematic sampling walks through a frame in arbitrary order, except in the periodic-cycle scenario."
        )
      ),
      shiny::actionButton(
        ns("sortear"),
        tr("Simular 400 amostras por desenho", "Simulate 400 samples per design"),
        class = "btn-sm btn-primary mt-1"
      )
    ),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header(tr(
          "Variabilidade de X̄ por plano amostral",
          "Variability of X̄ across sampling designs"
        )),
        bslib::card_body(shiny::plotOutput(ns("grafico_desenhos"), height = "350px"))
      ),
      bslib::card(
        bslib::card_header(tr(
          "Erro padrão, efeito de desenho (DEFF) e n efetivo",
          "Standard error, design effect (DEFF), and effective n"
        )),
        bslib::card_body(
          shiny::uiOutput(ns("tabela_desenhos")),
          shiny::p(
            class = "small text-muted mt-2 mb-0",
            tr(
              "EP e DEFF são exatos, calculados a partir da população inteira; o gráfico e a média de X̄ vêm dos 400 sorteios simulados.",
              "SE and DEFF are exact, computed from the whole population; the plot and the mean of X̄ come from the 400 simulated draws."
            )
          ),
          shiny::hr(),
          shiny::uiOutput(ns("diagnostico_desenhos"))
        )
      )
    ),
    bslib::layout_columns(
      col_widths = c(6, 6),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(
          shiny::p(tr(
            "Os quatro planos probabilísticos (AAS, sistemática, estratificada proporcional e conglomerados em um estágio) são não viesados para μ: a linha de μ corta o centro de todas as caixas (Bolfarine e Bussab, caps. 3, 4 e 7; planos descritos também em Morettin e Bussab, Problema 10.37, e Agresti e Finlay, seção 2.4). Como os estratos têm o mesmo tamanho, a alocação proporcional coincide com a uniforme. A escolha do desenho é um compromisso entre precisão e viabilidade de campo.",
            "All four probability designs (SRS, systematic, proportional stratified, and single-stage cluster sampling) are unbiased for μ: the μ line crosses the center of every box (Bolfarine & Bussab, chs. 3, 4, and 7; designs also described in Morettin & Bussab, Problem 10.37, and Agresti & Finlay, section 2.4). Because the strata have equal sizes, proportional allocation coincides with equal allocation. Choosing a design balances precision against field logistics."
          )),
          shiny::p(tr(
            "O efeito de desenho DEFF = Var(X̄_plano) / Var(X̄_AAS) compara o plano com uma AAS de mesmo n (Lohr, seção 7.5, eq. 7.5; Bolfarine e Bussab chamam a mesma razão de efeito do planejamento, EPA). Agresti e Finlay (seção 5.4, p. 124) o apresentam como o fator que infla o erro padrão da AAS. O n efetivo é o tamanho de uma AAS sem reposição com a mesma variância: n_ef = Nσ² / [Var(X̄_plano)(N − 1) + σ²], que nunca passa de N. Estratificar grupos distintos dá DEFF < 1 (n_ef > n); sortear poucos conglomerados parecidos por dentro dá DEFF > 1 (n_ef < n).",
            "The design effect DEFF = Var(X̄_design) / Var(X̄_SRS) compares a design with an SRS of the same n (Lohr, section 7.5, eq. 7.5; Bolfarine & Bussab call the same ratio the planning effect, EPA). Agresti & Finlay (section 5.4, p. 124) present it as the factor that inflates the SRS standard error. The effective n is the size of an SRS without replacement with the same variance: n_eff = Nσ² / [Var(X̄_design)(N − 1) + σ²], which never exceeds N. Stratifying distinct groups gives DEFF < 1 (n_eff > n); drawing a few internally similar clusters gives DEFF > 1 (n_eff < n)."
          )),
          shiny::p(
            class = "mb-0",
            shiny::strong(tr("Experimente:", "Try this:")),
            tr(
              " no cenário típico, veja a estratificada com DEFF abaixo de 1, os conglomerados bem acima de 1 e a sistemática perto de 1, oscilando com n porque há só k amostras possíveis. Passe para \"Conglomerados diversos por dentro\": cada conglomerado já mistura os três estratos, e o DEFF dos conglomerados cai abaixo de 1. Por fim, escolha \"Cadastro com ciclo periódico\" para ver a sistemática perder precisão quando o salto k coincide com o ciclo da lista.",
              " in the typical setting, note stratified DEFF below 1, cluster DEFF well above 1, and systematic DEFF near 1, moving with n because there are only k possible samples. Switch to \"Internally diverse clusters\": each cluster already mixes the three strata, and cluster DEFF falls below 1. Finally, choose \"Frame with periodic cycle\" to watch systematic sampling lose precision when the skip k matches the list's cycle."
            )
          )
        )
      ),
      cartao_cuidados(
        tr("Cuidados", "Watch out"),
        stats::setNames(
          list(
            tr(
              "na estratificada, sorteamos unidades dentro de todos os estratos, e bons estratos são homogêneos por dentro e diferentes entre si (Bolfarine e Bussab, cap. 4). Na amostragem por conglomerados, sorteamos apenas alguns conglomerados inteiros, o que dispensa cadastro prévio de indivíduos, mas exige amostra maior para a mesma precisão, porque unidades do mesmo conglomerado tendem a ser parecidas (Agresti e Finlay, seção 2.4, pp. 23-24).",
              "in stratified sampling we draw units within every stratum, and good strata are internally homogeneous and differ from one another (Bolfarine & Bussab, ch. 4). In cluster sampling we draw only some whole clusters, which avoids a prior frame of individuals but needs a larger sample for the same precision, because units within a cluster tend to be similar (Agresti & Finlay, section 2.4, pp. 23-24)."
            ),
            tr(
              "se o estudo usa estratificação desproporcional para garantir casos suficientes em subgrupos pequenos (Agresti e Finlay, seção 2.4, pp. 22-23), a média simples da amostra fica viesada; é preciso recompor μ ponderando pelas frações populacionais N_h / N (Gelman et al., seção 8.3, p. 207).",
              "if a survey uses disproportional stratification to secure enough cases in small subgroups (Agresti & Finlay, section 2.4, pp. 22-23), the unweighted sample mean is biased; recovering μ requires weighting by the population shares N_h / N (Gelman et al., section 8.3, p. 207)."
            ),
            tr(
              "aplicar a fórmula de AAS (z · s / √n) a pesquisas por conglomerados ou multiestágio subestima o erro padrão quando DEFF > 1 e produz intervalos estreitos demais. Na sistemática, uma única amostra não permite estimar sem viés a variância de X̄: a fórmula da AAS só serve se o cadastro estiver em ordem aleatória (Bolfarine e Bussab, seção 7.8).",
              "applying the SRS formula (z · s / √n) to cluster or multistage surveys understates the standard error when DEFF > 1 and yields intervals that are too narrow. With systematic sampling, a single sample cannot estimate Var(X̄) without bias: the SRS formula only works if the frame is in random order (Bolfarine & Bussab, section 7.8)."
            )
          ),
          c(
            tr("Todos os estratos vs. alguns conglomerados", "All strata vs. a sample of clusters"),
            tr("Pesos em alocação desproporcional", "Weights under disproportional allocation"),
            tr("Erro padrão fora da AAS", "Standard errors beyond SRS")
          )
        )
      )
    )
  )
}

mod_desenhos_server <- function(id, modo) {
  shiny::moduleServer(id, function(input, output, session) {
    pop <- shiny::reactive({
      shiny::req(input$estrutura)
      criar_pop_desenhos(input$estrutura)
    })

    sim <- shiny::reactive({
      input$sortear
      shiny::req(is.finite(input$n_tot))
      simular_desenhos(pop(), input$n_tot, 400L)
    })

    rotulos_desenhos <- function() {
      c(
        tr("AAS", "SRS"),
        tr("Sistemática", "Systematic"),
        tr("Estratificada", "Stratified"),
        tr("Conglomerados", "Cluster")
      )
    }

    output$grafico_desenhos <- shiny::renderPlot({
      s <- sim()
      p <- paleta_modo(modo())
      rot <- rotulos_desenhos()
      df <- data.frame(
        desenho = factor(rep(rot, each = length(s$aas)), levels = rot),
        media = c(s$aas, s$sistematica, s$estratificada, s$conglomerados),
        stringsAsFactors = FALSE
      )

      ggplot2::ggplot(df, ggplot2::aes(x = desenho, y = media, fill = desenho)) +
        ggplot2::geom_boxplot(alpha = 0.78, width = 0.52, colour = p$texto, outlier.alpha = 0.45) +
        ggplot2::geom_hline(yintercept = s$mu, colour = paleta_modo(modo())$referencia, linetype = "dashed", linewidth = 0.9) +
        ggplot2::scale_fill_manual(values = c(p$neutro, cores_viridis(3, modo()))) +
        ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
        ggplot2::labs(
          title = sprintf(
            tr("Distribuição de X̄ em 400 sorteios (n = %d em cada plano)", "Distribution of X̄ across 400 draws (n = %d per design)"),
            s$n_am
          ),
          subtitle = sprintf(
            com_cores(tr("Salto sistemático k = %d | Conglomerados: %d de %d | Linha {referencia_f}: μ = %s", "Systematic skip k = %d | Clusters: %d of %d | {Referencia} line: μ = %s"), modo()),
            s$k_salto, s$m_congl, s$n_congl_pop, fmt_num(s$mu, 1)
          ),
          x = NULL, y = "X̄"
        ) +
        tema_grafico(modo()) +
        ggplot2::theme(legend.position = "none")
    })

    output$tabela_desenhos <- shiny::renderUI({
      s <- sim()
      ex <- s$exato
      df <- data.frame(
        Desenho = rotulos_desenhos(),
        Media = fmt_num(c(mean(s$aas), mean(s$sistematica), mean(s$estratificada), mean(s$conglomerados)), 2),
        EP = fmt_num(sqrt(ex$var_exata), 2),
        DEFF = fmt_num(ex$deff, 2),
        NEf = fmt_num(round(ex$n_efetivo), 0),
        stringsAsFactors = FALSE
      )
      names(df) <- c(
        tr("Desenho", "Design"),
        tr("Média de X̄", "Mean of X̄"),
        tr("EP exato", "Exact SE"),
        "DEFF",
        tr("n efetivo", "Effective n")
      )
      tabela_html(df, c("", "num", "num", "num", "num"))
    })

    output$diagnostico_desenhos <- shiny::renderUI({
      s <- sim()
      msg <- switch(input$estrutura,
        padrao = tr(
          "Com estratos bem separados e conglomerados parecidos por dentro, a estratificada equivale a uma AAS maior (DEFF < 1), enquanto os conglomerados pagam pela semelhança interna (DEFF > 1). Com o cadastro em ordem arbitrária, a sistemática se comporta como uma AAS: o DEFF fica perto de 1 e varia com n porque há só k amostras possíveis.",
          "With well-separated strata and internally similar clusters, stratified sampling matches a larger SRS (DEFF < 1), while cluster sampling pays for within-cluster similarity (DEFF > 1). With the frame in arbitrary order, systematic sampling behaves like an SRS: its DEFF stays near 1 and moves with n because there are only k possible samples."
        ),
        congl_mistos = tr(
          "Cada conglomerado reúne 5 unidades de cada estrato, ou seja, já é uma pequena amostra estratificada. A correlação intraclasse fica negativa, e sortear conglomerados inteiros deixa de inflar a variância: o DEFF cai abaixo de 1.",
          "Each cluster holds 5 units from each stratum, so it is already a small stratified sample. The intraclass correlation turns negative, and drawing whole clusters no longer inflates the variance: DEFF falls below 1."
        ),
        ciclo_periodico = tr(
          "A lista tem período 12, e todo salto k possível aqui (12, 6, 4 ou 3) divide 12. Um início sorteado no pico pega todos os picos da lista, e um início fora dele não pega nenhum, por isso o DEFF da sistemática dispara (Bolfarine e Bussab, seção 7.8).",
          "The list has period 12, and every possible skip k here (12, 6, 4, or 3) divides 12. A random start on a peak hits every peak in the list, and a start off the peak hits none, so the systematic DEFF soars (Bolfarine & Bussab, section 7.8)."
        )
      )
      shiny::p(class = "mb-0 small", msg)
    })
  })
}
