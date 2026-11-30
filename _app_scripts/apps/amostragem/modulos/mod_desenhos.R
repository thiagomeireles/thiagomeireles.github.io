# =============================================================================
# Script:  mod_desenhos.R (Aba 2: Desenhos amostrais)
# Autor:  Thiago Meireles
# Atualizado: 2026-11-30
#
# Entrada:
#   - Estrutura da população (N = 720), tamanho total da amostra n e botão de
#     nova simulação
# Saída:
#   - Comparação de AAS, sistemática, estratificada e conglomerados com mesmo n,
#     efeito de desenho (DEFF) e tamanho efetivo n_ef = n / DEFF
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
          "Os quatro desenhos sorteiam exatamente o mesmo n em uma população com 3 estratos de 240 unidades e 48 conglomerados de 15 unidades.",
          "All four designs draw the exact same n from a population with 3 strata of 240 units and 48 clusters of 15 units."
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
            "Todos os quatro planos probabilísticos (AAS, sistemática, estratificada proporcional e conglomerados em um estágio) são não viesados para μ: a linha vermelha corta o centro de todas as caixas (Morettin e Bussab, Problema 10.37; Agresti e Finlay, seção 2.4). A escolha do desenho responde a um compromisso entre precisão estatística e viabilidade operacional de campo.",
            "All four probability designs (SRS, systematic, proportional stratified, and single-stage cluster sampling) are unbiased for μ: the red line crosses the center of every box (Morettin & Bussab, Problem 10.37; Agresti & Finlay, section 2.4). Choosing a design balances statistical precision against field logistics and frame availability."
          )),
          shiny::p(tr(
            "O efeito de desenho DEFF = Var(X̄_plano) / Var(X̄_AAS) resume quanto o plano ganha ou perde frente a uma AAS de mesmo tamanho n (Agresti e Finlay, seções 2.4 e 5.4). De forma mais específica, n_ef = n / DEFF indica quantas entrevistas independentes sob AAS entregariam o mesmo erro padrão: estratificar grupos distintos gera DEFF < 1 (n_ef > n), enquanto sortear poucos conglomerados internamente parecidos gera DEFF > 1 (n_ef < n).",
            "The design effect DEFF = Var(X̄_design) / Var(X̄_SRS) summarizes how much precision a plan gains or loses relative to an SRS of equal size n (Agresti & Finlay, sections 2.4 and 5.4). More specifically, n_eff = n / DEFF tells how many SRS interviews would yield the same standard error: stratifying distinct groups gives DEFF < 1 (n_eff > n), whereas sampling internally homogeneous clusters gives DEFF > 1 (n_eff < n)."
          )),
          shiny::p(
            class = "mb-0",
            shiny::strong(tr("Experimente:", "Try this:")),
            tr(
              " compare o cenário típico (estratificada com DEFF bem abaixo de 1; conglomerados com DEFF acima de 1) com \"Conglomerados diversos por dentro\", onde cada grupo já mistura valores baixos e altos e o DEFF dos conglomerados despenca. Em seguida, escolha \"Cadastro com ciclo periódico\" para ver a sistemática perder precisão quando o salto k coincide com o ciclo da lista.",
              " compare the typical field setting (stratified DEFF well below 1; cluster DEFF above 1) against \"Internally diverse clusters\", where each cluster mixes low and high values and cluster DEFF drops sharply. Next, switch to \"Frame with periodic cycle\" to watch systematic sampling lose precision when skip k aligns with the list's cycle."
            )
          )
        )
      ),
      cartao_cuidados(
        tr("Cuidados", "Watch out"),
        stats::setNames(
          list(
            tr(
              "na estratificada, sorteamos unidades dentro de todos os estratos (bons estratos são homogêneos por dentro e diferentes entre si); na amostragem por conglomerados, sorteamos apenas alguns conglomerados inteiros, o que dispensa cadastro individual prévio, mas exige conglomerados numerosos e internamente variados (Agresti e Finlay, seção 2.4).",
              "in stratified sampling we draw units from all strata (good strata are internally homogeneous and differ across strata); in cluster sampling we draw only a subset of clusters, avoiding a full population frame beforehand while requiring many internally diverse clusters (Agresti & Finlay, section 2.4)."
            ),
            tr(
              "se o estudo usa estratificação desproporcional para garantir fôlego em subgrupos pequenos, a média simples da amostra fica viesada; é obrigatório recompor μ ponderando pelas frações populacionais N_h / N (Agresti e Finlay, seção 2.4; Gelman et al., seção 8.3, eq. 8.7).",
              "if a survey uses disproportionate stratification to secure enough cases in small subgroups, the unweighted sample mean is biased; recovering μ requires weighting by population shares N_h / N (Agresti & Finlay, section 2.4; Gelman et al., section 8.3, eq. 8.7)."
            ),
            tr(
              "aplicar fórmulas padrão de intervalo de confiança (z · s / √n) em pesquisas por conglomerados ou multiestágio como se fossem AAS subestima o erro padrão quando DEFF > 1, produzindo intervalos artificialmente estreitos.",
              "applying textbook SRS confidence interval formulas (z · s / √n) to cluster or multistage surveys underestimates the standard error whenever DEFF > 1, yielding artificially narrow intervals."
            )
          ),
          c(
            tr("Todos os estratos vs. alguns conglomerados", "All strata vs. a sample of clusters"),
            tr("Pesos em alocação desproporcional", "Weights under disproportionate allocation"),
            tr("Ignorar DEFF subestima a incerteza", "Ignoring DEFF understates uncertainty")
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

    output$grafico_desenhos <- shiny::renderPlot({
      s <- sim()
      p <- paleta_modo(modo())
      rot <- c(
        tr("AAS", "SRS"),
        tr("Sistemática", "Systematic"),
        tr("Estratificada", "Stratified"),
        tr("Conglomerados", "Cluster")
      )
      df <- data.frame(
        desenho = factor(
          rep(rot, each = length(s$aas)),
          levels = rot
        ),
        media = c(s$aas, s$sistematica, s$estratificada, s$conglomerados),
        stringsAsFactors = FALSE
      )

      ggplot2::ggplot(df, ggplot2::aes(x = desenho, y = media, fill = desenho)) +
        ggplot2::geom_boxplot(alpha = 0.78, width = 0.52, colour = p$texto, outlier.alpha = 0.45) +
        ggplot2::geom_hline(yintercept = s$mu, colour = cores_app$referencia, linetype = "dashed", linewidth = 0.9) +
        ggplot2::scale_fill_manual(values = c(p$neutro, "#20c997", cores_app$destaque, "#f59f00")) +
        ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
        ggplot2::labs(
          title = sprintf(
            tr("Distribuição de X̄ em 400 sorteios (n = %d em cada plano)", "Distribution of X̄ across 400 draws (n = %d per design)"),
            s$n_am
          ),
          subtitle = sprintf(
            tr("Salto sistemático k = %d | Conglomerados: %d de %d | Linha vermelha: μ = %s", "Systematic skip k = %d | Clusters: %d of %d | Red line: μ = %s"),
            s$k_salto, s$m_congl, s$n_congl_pop, fmt_num(s$mu, 1)
          ),
          x = NULL, y = "X̄"
        ) +
        tema_grafico(modo())
    })

    output$tabela_desenhos <- shiny::renderUI({
      s <- sim()
      v_ref <- s$var_teo_aas
      vars_emp <- c(
        stats::var(s$aas),
        stats::var(s$sistematica),
        stats::var(s$estratificada),
        stats::var(s$conglomerados)
      )
      deffs <- c(1, vars_emp[-1] / v_ref)
      n_ef <- s$n_am / deffs

      df <- data.frame(
        Desenho = c(
          tr("AAS", "SRS"),
          tr("Sistemática", "Systematic"),
          tr("Estratificada", "Stratified"),
          tr("Conglomerados", "Cluster")
        ),
        Media = c(
          fmt_num(mean(s$aas), 2),
          fmt_num(mean(s$sistematica), 2),
          fmt_num(mean(s$estratificada), 2),
          fmt_num(mean(s$conglomerados), 2)
        ),
        EP = fmt_num(sqrt(vars_emp), 2),
        DEFF = fmt_num(deffs, 2),
        NEf = fmt_num(n_ef, 0),
        stringsAsFactors = FALSE
      )
      names(df) <- c(
        tr("Desenho", "Design"),
        tr("Média de X̄", "Mean of X̄"),
        tr("EP simulado", "Simulated SE"),
        "DEFF",
        tr("n efetivo", "Effective n")
      )
      tabela_html(df, c("", "num", "num", "num", "num"))
    })

    output$diagnostico_desenhos <- shiny::renderUI({
      s <- sim()
      msg <- switch(input$estrutura,
        padrao = tr(
          "Com estratos bem separados e conglomerados parecidos internamente, a estratificada atinge precisão equivalente a uma AAS muito maior (DEFF < 1), ao passo que conglomerados pagam o preço da homogeneidade intragrupo (DEFF > 1).",
          "With well-separated strata and internally homogeneous clusters, stratified sampling achieves the precision of a much larger SRS (DEFF < 1), whereas cluster sampling pays a variance penalty for within-cluster similarity (DEFF > 1)."
        ),
        congl_mistos = tr(
          "Quando cada conglomerado já reúne unidades diversas da população (correlação intraclasse negativa), sortear conglomerados inteiros deixa de inflar a variância e chega a superar a AAS.",
          "When each cluster already contains a diverse cross-section of the population (negative intraclass correlation), sampling whole clusters stops inflating variance and even outperforms SRS."
        ),
        ciclo_periodico = tr(
          "Como a lista tem período 12 e o salto sistemático k divide 12, um início sorteado no pico captura todos os picos da lista, fazendo o DEFF da sistemática disparar (Agresti e Finlay, seção 2.4).",
          "Because the frame has a period-12 cycle and the systematic skip k divides 12, a random start landing on a peak hits peaks throughout the frame, causing systematic DEFF to spike (Agresti & Finlay, section 2.4)."
        )
      )
      shiny::p(class = "mb-0 small", msg)
    })
  })
}
