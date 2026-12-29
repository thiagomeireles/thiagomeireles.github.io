# =============================================================================
# Script:  mod_ordinal.R (Aba 1: Modelos ordinais e chances proporcionais)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-29 (v0.3)
#
# Entrada:
#   - _app_scripts/apps/ordinais-selecao/modulos/dados.R
# Saída:
#   - UI e server do logit acumulado (Agresti e Finlay Ex. 15.6, simulação com
#     diagnóstico de chances proporcionais e preditor ordinal em simplex)
# =============================================================================

mod_ordinal_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 320,
      shiny::selectInput(
        ns("fonte_ord"),
        tr("Cenário / conjunto de dados", "Scenario / dataset"),
        choices = stats::setNames(
          c("ideologia_af", "simulacao", "preditor_ord"),
          c(
            tr("Ideologia × partido (Agresti e Finlay, Tab. 15.7)", "Ideology × party (Agresti & Finlay, Tab. 15.7)"),
            tr("Simulação contínua (chances proporcionais)", "Continuous simulation (proportional odds)"),
            tr("Preditor ordinal em simplex (McElreath, 12.4)", "Monotonic simplex predictor (McElreath, 12.4)")
          )
        ),
        selected = "ideologia_af"
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == 'ideologia_af'", ns("fonte_ord")),
        shiny::checkboxInput(
          ns("agrupar_3"),
          tr("Agrupar resposta em 3 categorias (p. 500)", "Collapse outcome to 3 categories (p. 500)"),
          value = FALSE
        ),
        shiny::radioButtons(
          ns("visao_af"),
          tr("Gráfico dos dados reais", "Real-data plot"),
          choices = stats::setNames(
            c("cat", "cum"),
            c(
              tr("Proporções observadas vs. previstas P(Y = j | X)", "Observed vs. fitted P(Y = j | X)"),
              tr("Probabilidades acumuladas P(Y ≤ j | X)", "Cumulative probabilities P(Y ≤ j | X)")
            )
          ),
          selected = "cat"
        )
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == 'simulacao'", ns("fonte_ord")),
        shiny::selectInput(
          ns("k_cat"),
          tr("Número de categorias (K)", "Number of categories (K)"),
          choices = stats::setNames(c(3L, 4L, 5L), c("3", "4", "5")),
          selected = 4L
        ),
        shiny::sliderInput(
          ns("n_obs"),
          tr("Tamanho da amostra (n)", "Sample size (n)"),
          min = 100L, max = 600L, value = 300L, step = 50L
        ),
        shiny::sliderInput(
          ns("beta_true"),
          tr("Inclinação verdadeira (β)", "True slope (β)"),
          min = -2.0, max = 2.5, value = 1.2, step = 0.1
        ),
        shiny::sliderInput(
          ns("espalhamento"),
          tr("Espaçamento dos cortes (α)", "Cutpoint spacing (α)"),
          min = 0.5, max = 1.8, value = 1.0, step = 0.1
        ),
        shiny::sliderInput(
          ns("violacao_po"),
          tr("Violação de chances proporcionais (Δβ)", "Proportional-odds violation (Δβ)"),
          min = 0.0, max = 1.2, value = 0.0, step = 0.1
        ),
        shiny::radioButtons(
          ns("visao_ord"),
          tr("Gráfico principal", "Main plot"),
          choices = stats::setNames(
            c("cum", "cat"),
            c(
              tr("Probabilidade acumulada P(Y ≤ j | X)", "Cumulative probability P(Y ≤ j | X)"),
              tr("Probabilidade por categoria P(Y = j | X)", "Category probability P(Y = j | X)")
            )
          ),
          selected = "cum"
        ),
        shiny::checkboxInput(
          ns("mostrar_livre"),
          tr("Sobrepor logits binários livres", "Overlay unconstrained binary logits"),
          value = FALSE
        )
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == 'preditor_ord'", ns("fonte_ord")),
        shiny::sliderInput(
          ns("n_pred"),
          tr("Tamanho da amostra (n)", "Sample size (n)"),
          min = 150L, max = 600L, value = 350L, step = 50L
        ),
        shiny::sliderInput(
          ns("beta_e"),
          tr("Efeito total do preditor ordinal (β_E)", "Total ordinal predictor effect (β_E)"),
          min = 0.4, max = 2.8, value = 1.8, step = 0.2
        ),
        shiny::sliderInput(
          ns("conc_salto"),
          tr("Fração do salto concentrada no nível 4 (δ₃)", "Jump share concentrated at level 4 (δ₃)"),
          min = 0.25, max = 0.85, value = 0.75, step = 0.05
        )
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] != 'ideologia_af'", ns("fonte_ord")),
        shiny::actionButton(
          ns("sortear"),
          tr("Nova amostra", "New sample"),
          class = "btn-outline-primary w-100 mt-1"
        )
      )
    ),
    bslib::layout_columns(
      col_widths = c(3, 3, 3, 3),
      bslib::value_box(
        title = shiny::textOutput(ns("lbl_vb1")),
        value = shiny::textOutput(ns("vb_beta")),
        theme = "primary"
      ),
      bslib::value_box(
        title = shiny::textOutput(ns("lbl_vb2")),
        value = shiny::textOutput(ns("vb_or")),
        theme = "info"
      ),
      bslib::value_box(
        title = shiny::textOutput(ns("lbl_vb3")),
        value = shiny::textOutput(ns("vb_lrt")),
        theme = "primary"
      ),
      bslib::value_box(
        title = shiny::textOutput(ns("lbl_vb4")),
        value = shiny::textOutput(ns("vb_r2")),
        theme = "info"
      )
    ),
    bslib::card(
      bslib::card_header(tr("Probabilidades acumuladas, categorias e trajetória monotônica", "Cumulative probabilities, categories and monotonic path")),
      bslib::card_body(
        shiny::plotOutput(ns("grafico_ord"), height = "370px"),
        shiny::p(class = "text-muted small mb-0", shiny::textOutput(ns("nota_ord")))
      )
    ),
    bslib::card(
      bslib::card_header(tr("Estimativas por máxima verossimilhança e comparações", "Maximum likelihood estimates and comparisons")),
      bslib::card_body(shiny::uiOutput(ns("tabela_ord")))
    ),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(
          shiny::p(tr(
            "Escalas ordinais (1, 2, …, K) registram hierarquia sem definir distância métrica entre níveis vizinhos. Tratar esses códigos como resposta contínua em MQO força degraus idênticos e permite previsões fora de [1, K]. Seguindo McCullagh (1980), Agresti e Finlay (2009, seção 15.4) e McElreath (2020, seção 12.3), o modelo de logits acumulados especifica logit[P(Y ≤ j | X)] = αⱼ − βX para j = 1, …, K − 1, estimando os pontos de corte α₁ < α₂ < … < α_{K−1} por máxima verossimilhança multinomial (Morettin e Bussab, 2010, seção 11.5) com erros-padrão via informação observada e Método Delta (Casella e Berger, 2002, Teorema 10.1.12 e eq. 10.1.7).",
            "Ordinal scales (1, 2, …, K) record rank order without defining metric distances between adjacent levels. Treating numeric codes as continuous in OLS forces equal steps and allows predictions outside [1, K]. Following McCullagh (1980), Agresti and Finlay (2009, sec. 15.4) and McElreath (2020, sec. 12.3), the cumulative logit model writes logit[P(Y ≤ j | X)] = αⱼ − βX for j = 1, …, K − 1, estimating ordered cutpoints α₁ < α₂ < … < α_{K−1} via multinomial maximum likelihood (Morettin and Bussab, 2010, sec. 11.5) with observed-information and Delta Method standard errors (Casella and Berger, 2002, Theorem 10.1.12 and eq. 10.1.7)."
          )),
          shiny::p(tr(
            "Na formulação por variável contínua latente y* = βX + ε com erro logístico padrão (Gelman et al., 2013, seção 16.2), observar Y ≤ j equivale a y* ≤ αⱼ, o que gera P(Y ≤ j | X) = Λ(αⱼ − βX) e justifica o sinal negativo: quando β > 0, valores maiores de X deslocam a distribuição para categorias mais altas e multiplicam as chances (odds) de Y ≤ j por e^−β em todos os cortes (chances proporcionais). No Exemplo 15.6 de Agresti e Finlay (Tabela 15.7, GSS 2004, jovens de 18 a 30 anos), β̂ = −2,241 para democratas (x = 1) na escala de conservadorismo equivale a e^2,241 = 9,41 (impresso 9,4) vezes as chances de responder na direção mais liberal, ainda que o desenho observacional não estabeleça relação causal entre filiação e ideologia.",
            "Under the latent continuous variable formulation y* = βX + ε with standard logistic error (Gelman et al., 2013, sec. 16.2), observing Y ≤ j corresponds to y* ≤ αⱼ, yielding P(Y ≤ j | X) = Λ(αⱼ − βX) and explaining the minus sign: when β > 0, higher X shifts mass toward upper categories and multiplies the odds of Y ≤ j by e^−β across every cutpoint (proportional odds). In Agresti and Finlay's Example 15.6 (Table 15.7, 2004 GSS, ages 18–30), β̂ = −2.241 for Democrats (x = 1) on the conservatism scale yields e^2.241 = 9.41 (printed 9.4) times the odds of responding in a more liberal direction, although the observational survey design does not establish causation."
          )),
          shiny::p(shiny::strong(tr("Experimente: ", "Try it: ")), tr(
            "(1) nos dados de ideologia, marque o agrupamento em 3 categorias e verifique a invariância destacada por Agresti e Finlay (p. 500): β̂ vai de −2,241 para −2,258, enquanto a inclinação do MQO muda de escala (−1,35 para −0,85); o teste de chances proporcionais na nota não rejeita em nenhum dos dois agrupamentos (p = 0,15 com 5 categorias e 0,32 com 3); (2) na simulação, eleve Δβ para 0,4 ou mais e ative os logits livres: com n = 300, o teste contra o logit acumulado irrestrito já rejeita em cerca de 9 de cada 10 amostras, e com Δβ = 0 rejeita perto dos 5% nominais; e (3) no preditor ordinal em simplex, compare δ₃ = 0,25 (degraus iguais) com δ₃ = 0,80 para ver como o escore linear distorce saltos concentrados num único nível.",
            "(1) on the ideology dataset, check the 3-category grouping to verify Agresti and Finlay's (p. 500) invariance property: β̂ moves only from −2.241 to −2.258 while the OLS slope changes scale (−1.35 to −0.85); the proportional-odds test in the note does not reject under either grouping (p = 0.15 with 5 categories and 0.32 with 3); (2) in the simulation, raise Δβ to 0.4 or more and overlay the unconstrained logits: with n = 300, the test against the unrestricted cumulative logit already rejects in about 9 of every 10 samples, and with Δβ = 0 it rejects close to the nominal 5%; and (3) in the simplex predictor mode, compare δ₃ = 0.25 (equal steps) against δ₃ = 0.80 to see how linear scores distort a sharp threshold jump."
          ))
        )
      ),
      cartao_cuidados(
        tr("Cuidados", "Watch out"),
        stats::setNames(
          list(
            tr(
              "Agresti e Finlay, SPSS, McElreath e MASS::polr escrevem αⱼ − βX (razão de chances de Y ≤ j igual a e^−β), ao passo que SAS PROC LOGISTIC e VGAM usam αⱼ + βX e invertem o sinal reportado.",
              "Agresti and Finlay, SPSS, McElreath and MASS::polr write αⱼ − βX (odds ratio for Y ≤ j equal to e^−β), whereas SAS PROC LOGISTIC and VGAM write αⱼ + βX and flip the sign."
            ),
            tr(
              "o modelo de chances proporcionais capta deslocamentos de posição, mas falha quando grupos diferem apenas em dispersão (ex.: um grupo concentrado no centro e outro polarizado nos extremos, Agresti e Finlay, 2009, p. 500) ou quando as inclinações βⱼ divergem entre cortes.",
              "the proportional-odds model captures location shifts, but fails when groups differ in dispersion rather than location (e.g., one group concentrated in the middle and another polarized at both extremes, Agresti and Finlay, 2009, p. 500) or when slopes βⱼ vary across cuts."
            ),
            tr(
              "quando a variável ordinal entra como explicativa, escores lineares são parcimoniosos (Agresti e Finlay, p. 500), mas podem ocultar degraus não lineares; McElreath (2020, seção 12.4) e Bürkner e Charpentier (2020) estimam incrementos fracionários δⱼ ≥ 0 num simplex (Σδⱼ = 1).",
              "when an ordinal variable enters as a predictor, linear scores are parsimonious (Agresti and Finlay, p. 500) yet can hide nonlinear jumps; McElreath (2020, sec. 12.4) and Bürkner and Charpentier (2020) estimate fractional increments δⱼ ≥ 0 on a simplex (Σδⱼ = 1)."
            )
          ),
          c(
            tr("Convenção de sinal", "Sign convention"),
            tr("Dispersão e proporcionalidade", "Dispersion & proportionality"),
            tr("Preditor ordinal em simplex", "Simplex ordinal predictor")
          )
        )
      )
    )
  )
}

mod_ordinal_server <- function(id, modo) {
  shiny::moduleServer(id, function(input, output, session) {
    gatilho <- shiny::reactiveVal(0L)
    shiny::observeEvent(input$sortear, {
      gatilho(gatilho() + 1L)
    })

    n_deb <- shiny::debounce(shiny::reactive(input$n_obs), 200)
    beta_deb <- shiny::debounce(shiny::reactive(input$beta_true), 200)
    esp_deb <- shiny::debounce(shiny::reactive(input$espalhamento), 200)
    viol_deb <- shiny::debounce(shiny::reactive(input$violacao_po), 200)

    np_deb <- shiny::debounce(shiny::reactive(input$n_pred), 200)
    be_deb <- shiny::debounce(shiny::reactive(input$beta_e), 200)
    cs_deb <- shiny::debounce(shiny::reactive(input$conc_salto), 200)

    # Base latente no tamanho máximo (n_max = 600): mover n preserva as primeiras observações
    base_lat <- shiny::reactive({
      gatilho()
      gerar_base_ordinal(n_max = 600L)
    })

    res_ord <- shiny::reactive({
      fonte <- input$fonte_ord
      shiny::req(fonte %in% c("ideologia_af", "simulacao", "preditor_ord"))

      if (identical(fonte, "ideologia_af")) {
        ag3 <- isTRUE(input$agrupar_3)
        dados_af <- dados_ideologia_af(agrupar_3 = ag3)
        mod <- ajustar_logit_ordinal(dados_af$df$x, dados_af$df$y, k = dados_af$k)
        livre <- ajustar_logit_nao_proporcional(dados_af$df$x, dados_af$df$y, k = dados_af$k, mod_po = mod)
        pred_grupos <- predizer_ordinal(mod, c(0, 1))
        list(fonte = fonte, af = dados_af, df = dados_af$df, mod = mod, livre = livre, pred_grupos = pred_grupos)
      } else if (identical(fonte, "simulacao")) {
        k <- as.integer(input$k_cat)
        n <- n_deb()
        beta <- beta_deb()
        esp <- esp_deb()
        viol <- viol_deb()
        shiny::req(is.finite(k), is.finite(n), is.finite(beta), is.finite(esp), is.finite(viol))

        df <- construir_dados_ordinal(base_lat(), n = as.integer(n), beta = beta, espalhamento = esp, violacao_po = viol, k = k)
        mod <- ajustar_logit_ordinal(df$x, df$y, k = k)
        livre <- ajustar_logit_nao_proporcional(df$x, df$y, k = k, mod_po = mod)
        x_grid <- seq(-2.8, 2.8, length.out = 140L)
        pred <- predizer_ordinal(mod, x_grid)
        list(fonte = fonte, df = df, mod = mod, livre = livre, pred = pred, x_grid = x_grid)
      } else {
        n <- np_deb()
        be <- be_deb()
        cs <- cs_deb()
        shiny::req(is.finite(n), is.finite(be), is.finite(cs))
        sim_p <- construir_dados_preditor_ordinal(base_lat(), n = as.integer(n), beta_e = be, concentracao_salto = cs, k = 4L)
        aj_p <- ajustar_preditor_ordinal_simplex(sim_p$df$e_ord, sim_p$df$y, m_niveis = 5L, k = 4L)
        list(fonte = fonte, df = sim_p$df, sim_p = sim_p, aj_p = aj_p)
      }
    })

    output$lbl_vb1 <- shiny::renderText({
      if (identical(input$fonte_ord, "preditor_ord")) {
        tr("β̂_E (simplex monotônico)", "β̂_E (monotonic simplex)")
      } else {
        tr("β̂ (logit ordenado)", "β̂ (ordered logit)")
      }
    })

    output$lbl_vb2 <- shiny::renderText({
      if (identical(input$fonte_ord, "preditor_ord")) {
        tr("β̂ (escore linear [0, 1])", "β̂ (linear score [0, 1])")
      } else {
        tr("Razão de chances acum. (e^−β̂)", "Cumulative odds ratio (e^−β̂)")
      }
    })

    output$lbl_vb3 <- shiny::renderText({
      if (identical(input$fonte_ord, "preditor_ord")) {
        tr("Maior salto estimado (δ̂₃)", "Largest estimated step (δ̂₃)")
      } else {
        tr("LRT vs. nulo (valor-p)", "LRT vs. null (p-value)")
      }
    })

    output$lbl_vb4 <- shiny::renderText({
      if (identical(input$fonte_ord, "preditor_ord")) {
        tr("LRT simplex vs. linear (gl = 3)", "LRT simplex vs. linear (df = 3)")
      } else {
        tr("Pseudo-R² (McFadden)", "Pseudo-R² (McFadden)")
      }
    })

    output$vb_beta <- shiny::renderText({
      r <- res_ord()
      if (identical(r$fonte, "preditor_ord")) fmt_num(r$aj_p$beta_simplex, 3L) else fmt_num(r$mod$beta, 3L)
    })

    output$vb_or <- shiny::renderText({
      r <- res_ord()
      if (identical(r$fonte, "preditor_ord")) {
        fmt_num(r$aj_p$mod_linear$beta, 3L)
      } else {
        fmt_num(r$mod$or_acumulado, 2L)
      }
    })

    output$vb_lrt <- shiny::renderText({
      r <- res_ord()
      if (identical(r$fonte, "preditor_ord")) {
        fmt_pct(r$aj_p$delta[3L], 1L)
      } else {
        paste0(fmt_num(r$mod$lrt, 2L), " (", sprintf_p(r$mod$p_lrt), ")")
      }
    })

    output$vb_r2 <- shiny::renderText({
      r <- res_ord()
      if (identical(r$fonte, "preditor_ord")) {
        paste0(fmt_num(r$aj_p$lrt_vs_linear, 2L), " (", sprintf_p(r$aj_p$p_vs_linear), ")")
      } else {
        fmt_num(r$mod$pseudo_r2, 3L)
      }
    })

    output$grafico_ord <- shiny::renderPlot({
      r <- res_ord()
      m <- modo()
      pal <- paleta_modo(m)

      if (identical(r$fonte, "ideologia_af")) {
        k <- r$af$k
        tab_obs <- r$af$tabela_contingencia
        prop_obs <- tab_obs / rowSums(tab_obs)
        nomes_part <- c(tr("Republicano (x = 0)", "Republican (x = 0)"), tr("Democrata (x = 1)", "Democrat (x = 1)"))

        if (identical(input$visao_af, "cat")) {
          df_bar <- data.frame(
            categoria = factor(rep(r$af$rotulos, times = 4L), levels = r$af$rotulos),
            partido = factor(rep(rep(nomes_part, each = k), times = 2L), levels = nomes_part),
            tipo = factor(
              rep(c(tr("Observado", "Observed"), tr("Previsto (PO)", "Fitted (PO)")), each = 2L * k),
              levels = c(tr("Observado", "Observed"), tr("Previsto (PO)", "Fitted (PO)"))
            ),
            prob = c(prop_obs[1L, ], prop_obs[2L, ], r$pred_grupos$p_cat[1L, ], r$pred_grupos$p_cat[2L, ])
          )
          cores_tipo <- c(pal$destaque, pal$referencia)

          ggplot2::ggplot(df_bar, ggplot2::aes(x = categoria, y = prob, fill = tipo)) +
            ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.72), width = 0.64, alpha = 0.88) +
            ggplot2::facet_wrap(~ partido, ncol = 2L) +
            ggplot2::scale_fill_manual(values = cores_tipo, name = NULL) +
            ggplot2::scale_y_continuous(limits = c(0, 0.62), labels = rotulos_eixo()) +
            ggplot2::labs(
              title = tr("Ideologia por partido: observado vs. modelo ordinal",
                         "Ideology by party: observed vs. ordinal model"),
              subtitle = sprintf(
                tr("Agresti e Finlay, Tabela 15.7 (n = 165) | Razão de chances acumulada = %s",
                   "Agresti & Finlay, Table 15.7 (n = 165) | Cumulative odds ratio = %s"),
                fmt_num(r$mod$or_acumulado, 2L)
              ),
              x = NULL,
              y = "P(Y = j | X)"
            ) +
            tema_grafico(m) +
            ggplot2::theme(
              legend.position = "bottom",
              strip.text = ggplot2::element_text(face = "bold", colour = pal$texto),
              axis.text.x = ggplot2::element_text(angle = 16, hjust = 1)
            )
        } else {
          n_cortes <- k - 1L
          cum_obs <- rbind(cumsum(prop_obs[1L, ])[-k], cumsum(prop_obs[2L, ])[-k])
          rot_c <- paste0("Y <= ", seq_len(n_cortes))
          df_cum <- data.frame(
            corte = factor(rep(rot_c, times = 4L), levels = rot_c),
            partido = factor(rep(rep(nomes_part, each = n_cortes), times = 2L), levels = nomes_part),
            tipo = factor(
              rep(c(tr("Observado", "Observed"), tr("Previsto (PO)", "Fitted (PO)")), each = 2L * n_cortes),
              levels = c(tr("Observado", "Observed"), tr("Previsto (PO)", "Fitted (PO)"))
            ),
            prob = c(cum_obs[1L, ], cum_obs[2L, ], r$pred_grupos$p_cum[1L, ], r$pred_grupos$p_cum[2L, ])
          )
          cores_p <- c(pal$apoio, pal$destaque)

          ggplot2::ggplot(df_cum, ggplot2::aes(x = corte, y = prob, color = partido, linetype = tipo, group = interaction(partido, tipo))) +
            ggplot2::geom_line(linewidth = 1.1) +
            ggplot2::geom_point(size = 2.8) +
            ggplot2::scale_color_manual(values = cores_p, name = tr("Partido", "Party")) +
            ggplot2::scale_linetype_manual(values = c("dashed", "solid"), name = tr("Série", "Series")) +
            ggplot2::guides(linetype = ggplot2::guide_legend(override.aes = list(color = pal$texto))) +
            ggplot2::scale_y_continuous(limits = c(0, 1), labels = rotulos_eixo()) +
            ggplot2::labs(
              title = tr("Probabilidades acumuladas por partido",
                         "Cumulative probabilities by party"),
              subtitle = tr("Na escala logit, a distância entre os partidos é constante em todos os cortes",
                            "On the logit scale, the party gap is constant across all cutpoints"),
              x = tr("Corte acumulado", "Cumulative cutpoint"),
              y = "P(Y <= j | X)"
            ) +
            tema_grafico(m) +
            ggplot2::theme(legend.position = "bottom", legend.box = "vertical")
        }
      } else if (identical(r$fonte, "simulacao")) {
        k <- r$mod$k
        n_cortes <- k - 1L
        cores_cat <- cores_viridis(if (identical(input$visao_ord, "cum")) n_cortes else k, modo = m)

        if (identical(input$visao_ord, "cum")) {
          df_plot <- purrr::map(seq_len(n_cortes), function(j) {
            data.frame(
              x = r$x_grid,
              prob = r$pred$p_cum[, j],
              grupo = paste0("Y <= ", j),
              stringsAsFactors = FALSE
            )
          }) |>
            purrr::list_rbind()
          df_plot$grupo <- factor(df_plot$grupo, levels = unique(df_plot$grupo))

          g <- ggplot2::ggplot(df_plot, ggplot2::aes(x = x, y = prob, color = grupo)) +
            ggplot2::geom_line(linewidth = 1.15)

          if (isTRUE(input$mostrar_livre)) {
            df_liv <- purrr::map(seq_len(n_cortes), function(j) {
              data.frame(
                x = r$x_grid,
                prob = stats::plogis(r$livre$tabela$alfa[j] - r$livre$tabela$beta[j] * r$x_grid),
                grupo = paste0("Y <= ", j),
                stringsAsFactors = FALSE
              )
            }) |>
              purrr::list_rbind()
            df_liv$grupo <- factor(df_liv$grupo, levels = levels(df_plot$grupo))
            g <- g + ggplot2::geom_line(data = df_liv, linetype = "dashed", linewidth = 0.85, alpha = 0.9)
          }

          g +
            ggplot2::scale_color_manual(values = cores_cat, name = tr("Corte acumulado", "Cumulative cut")) +
            ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
            ggplot2::scale_y_continuous(limits = c(0, 1), labels = rotulos_eixo()) +
            ggplot2::labs(
              title = tr("Probabilidades acumuladas P(Y <= j | X)", "Cumulative probabilities P(Y <= j | X)"),
              subtitle = if (isTRUE(input$mostrar_livre)) {
                tr("Linhas contínuas: chances proporcionais | Tracejadas: logits binários livres",
                   "Solid lines: proportional odds | Dashed lines: unconstrained binary logits")
              } else {
                tr("As curvas não se cruzam porque os cortes ordenados compartilham a mesma inclinação",
                   "Curves never cross because the ordered cutpoints share one common slope")
              },
              x = "X",
              y = "P(Y <= j | X)"
            ) +
            tema_grafico(m) +
            ggplot2::theme(legend.position = "bottom")
        } else {
          df_plot <- purrr::map(seq_len(k), function(j) {
            data.frame(
              x = r$x_grid,
              prob = r$pred$p_cat[, j],
              grupo = paste0("Y = ", j),
              stringsAsFactors = FALSE
            )
          }) |>
            purrr::list_rbind()
          df_plot$grupo <- factor(df_plot$grupo, levels = unique(df_plot$grupo))

          ggplot2::ggplot(df_plot, ggplot2::aes(x = x, y = prob, fill = grupo)) +
            ggplot2::geom_area(alpha = 0.78, color = pal$fundo, linewidth = 0.25) +
            ggplot2::scale_fill_manual(values = cores_cat, name = tr("Categoria", "Category")) +
            ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
            ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
            ggplot2::coord_cartesian(ylim = c(0, 1)) +
            ggplot2::labs(
              title = tr("Probabilidades por categoria P(Y = j | X)", "Category probabilities P(Y = j | X)"),
              subtitle = tr("Obtidas por subtração entre probabilidades acumuladas vizinhas (McElreath, eq. 12.2)",
                            "Obtained by subtracting adjacent cumulative probabilities (McElreath, eq. 12.2)"),
              x = "X",
              y = "P(Y = j | X)"
            ) +
            tema_grafico(m) +
            ggplot2::theme(legend.position = "bottom")
        }
      } else {
        niveis <- 1:5
        rot_curvas <- c(
          tr("Verdadeiro (gerador)", "True (DGP)"),
          tr("Simplex monotônico", "Monotonic simplex"),
          tr("Escore linear", "Linear score")
        )
        df_m <- data.frame(
          nivel = rep(niveis, times = 3L),
          efeito = c(
            r$sim_p$beta_true * r$sim_p$cum_true,
            r$aj_p$beta_simplex * r$aj_p$cum_delta,
            r$aj_p$mod_linear$beta * ((niveis - 1) / 4)
          ),
          curva = factor(rep(rot_curvas, each = 5L), levels = rot_curvas)
        )
        cores_m <- cores_viridis(3L, modo = m)

        ggplot2::ggplot(df_m, ggplot2::aes(x = nivel, y = efeito, color = curva, linetype = curva)) +
          ggplot2::geom_line(linewidth = 1.15) +
          ggplot2::geom_point(size = 2.8) +
          ggplot2::scale_color_manual(values = cores_m, name = NULL) +
          ggplot2::scale_linetype_manual(values = c("dotted", "solid", "dashed"), name = NULL) +
          ggplot2::scale_x_continuous(breaks = 1:5) +
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          ggplot2::labs(
            title = tr("Preditor ordinal: trajetória acumulada",
                       "Ordinal predictor: cumulative trajectory"),
            subtitle = tr("O simplex estima a fração de cada degrau, enquanto o escore linear impõe 25% por nível",
                          "The simplex estimates each step share, whereas a linear score forces 25% per level"),
            x = tr("Nível do preditor ordinal E (1..5)", "Ordinal predictor level E (1..5)"),
            y = tr("Efeito acumulado (logit)", "Cumulative shift (logit)")
          ) +
          tema_grafico(m) +
          ggplot2::theme(legend.position = "bottom")
      }
    }, bg = "transparent", alt = shiny::reactive({
      if (identical(input$fonte_ord, "preditor_ord")) {
        tr("Trajetória acumulada do preditor ordinal comparando simplex monotônico e escore linear.",
           "Cumulative ordinal predictor trajectory comparing monotonic simplex and linear score.")
      } else {
        tr("Gráfico de probabilidades acumuladas ou por categoria ajustadas por logit ordenado.",
           "Plot of cumulative or category probabilities fitted by an ordered logit model.")
      }
    }))

    output$nota_ord <- shiny::renderText({
      r <- res_ord()
      if (identical(r$fonte, "ideologia_af")) {
        b_mqo <- unname(stats::coef(r$mod$mqo)[2L])
        sprintf(
          tr(
            "−2 log L: nulo = %s → modelo = %s (RV = %s, gl = 1, %s) | IC 95%% de Wald para e^−β: [%s; %s] | Teste de chances proporcionais (vs. logit acumulado irrestrito, aqui saturado, gl = %d): RV = %s (%s) | Qui-quadrado de Pearson (ignora ordem, gl = %d): %s (%s) | Gama ordinal γ̂ = %s | Inclinação MQO nos códigos 1..%d: %s.",
            "−2 log L: null = %s → model = %s (LR = %s, df = 1, %s) | 95%% Wald CI for e^−β: [%s, %s] | Proportional-odds test (vs. unrestricted cumulative logit, here saturated, df = %d): LR = %s (%s) | Pearson chi-squared (ignores order, df = %d): %s (%s) | Ordinal gamma γ̂ = %s | OLS slope on codes 1..%d: %s."
          ),
          fmt_num(r$mod$m2ll_nulo, 1L), fmt_num(r$mod$m2ll_mod, 1L),
          fmt_num(r$mod$lrt, 2L), sprintf_p(r$mod$p_lrt),
          fmt_num(r$mod$or_ic[1L], 2L), fmt_num(r$mod$or_ic[2L], 2L),
          r$livre$gl_po, fmt_num(r$livre$lrt_po, 2L), sprintf_p(r$livre$p_po),
          r$af$gl_chi2, fmt_num(r$af$chi2, 2L), sprintf_p(r$af$p_chi2),
          fmt_num(r$af$gamma_gk, 3L), r$mod$k, fmt_num(b_mqo, 3L)
        )
      } else if (identical(r$fonte, "simulacao")) {
        b_mqo <- unname(stats::coef(r$mod$mqo)[2L])
        msg_base <- sprintf(
          tr(
            "Amostra n = %d | Inclinação MQO sobre códigos 1..%d: %s | Log-verossimilhança PO: %s | Teste LRT de chances proporcionais (vs. logit acumulado irrestrito, gl = %d): %s (%s).",
            "Sample n = %d | OLS slope on codes 1..%d: %s | PO log-likelihood: %s | Proportional-odds LRT (vs. unrestricted cumulative logit, df = %d): %s (%s)."
          ),
          nrow(r$df), r$mod$k, fmt_num(b_mqo, 3L), fmt_num(r$mod$log_lik, 2L),
          r$livre$gl_po, fmt_num(r$livre$lrt_po, 2L), sprintf_p(r$livre$p_po)
        )
        if (r$livre$cruzou) {
          paste0(
            msg_base,
            tr(
              " Os logits binários separados se cruzaram dentro da amostra observada.",
              " The separate binary logits crossed within the observed sample."
            )
          )
        } else {
          msg_base
        }
      } else {
        d_str <- paste(purrr::map_chr(r$aj_p$delta, \(v) fmt_pct(v, 1L)), collapse = " | ")
        sprintf(
          tr(
            "Amostra n = %d | β_E verdadeiro = %s | Incrementos estimados do simplex (δ̂₁..δ̂₄, soma = 100%%): %s.",
            "Sample n = %d | True β_E = %s | Estimated simplex increments (δ̂₁..δ̂₄, sum = 100%%): %s."
          ),
          nrow(r$df), fmt_num(r$sim_p$beta_true, 2L), d_str
        )
      }
    })

    output$tabela_ord <- shiny::renderUI({
      r <- res_ord()

      if (identical(r$fonte, "preditor_ord")) {
        aj <- r$aj_p
        linhas_d <- purrr::map(1:4, function(j) {
          data.frame(
            termo = sprintf(tr("δ%d (salto %d → %d)", "δ%d (step %d → %d)"), j, j, j + 1L),
            verdadeiro = fmt_pct(r$sim_p$delta_true[j], 1L),
            simplex = fmt_pct(aj$delta[j], 1L),
            linear = fmt_pct(0.25, 1L),
            leitura = sprintf(tr("acumulado até nível %d: %s", "cumulative up to level %d: %s"),
                              j + 1L, fmt_pct(aj$cum_delta[j + 1L], 1L)),
            stringsAsFactors = FALSE
          )
        }) |>
          purrr::list_rbind()

        linha_b <- data.frame(
          termo = tr("β_E (efeito total nível 1 → 5)", "β_E (total effect level 1 → 5)"),
          verdadeiro = fmt_num(r$sim_p$beta_true, 3L),
          simplex = paste0(fmt_num(aj$beta_simplex, 3L), " (EP ", fmt_num(aj$se_simplex, 3L), ")"),
          linear = paste0(fmt_num(aj$mod_linear$beta, 3L), " (EP ", fmt_num(aj$mod_linear$se_beta, 3L), ")"),
          leitura = sprintf("log L: %s vs. %s", fmt_num(aj$log_lik_simplex, 1L), fmt_num(aj$mod_linear$log_lik, 1L)),
          stringsAsFactors = FALSE
        )

        tab <- rbind(linha_b, linhas_d)
        names(tab) <- c(
          tr("Parâmetro", "Parameter"),
          tr("Verdadeiro", "True"),
          tr("Simplex monotônico", "Monotonic simplex"),
          tr("Escore linear", "Linear score"),
          tr("Leitura", "Reading")
        )
        return(tabela_html(tab, classes = c("", "num", "num", "num", "leitura")))
      }

      m <- r$mod
      n_cortes <- m$k - 1L

      linhas_cortes <- purrr::map(seq_len(n_cortes), function(j) {
        z_a <- if (is.finite(m$se_alfa[j]) && m$se_alfa[j] > 0) (m$alfa[j] / m$se_alfa[j])^2 else NA_real_
        data.frame(
          parametro = paste0("α", j, " (", tr("corte Y ≤ ", "cut Y ≤ "), j, ")"),
          restrito = fmt_num(m$alfa[j], 3L),
          ep = fmt_num(m$se_alfa[j], 3L),
          wald = fmt_num(z_a, 2L),
          livre = paste0(
            "α̂", j, " = ", fmt_num(r$livre$tabela$alfa[j], 2L),
            " | β̂", j, " = ", fmt_num(r$livre$tabela$beta[j], 2L)
          ),
          stringsAsFactors = FALSE
        )
      }) |>
        purrr::list_rbind()

      linha_beta <- data.frame(
        parametro = tr("β (inclinação comum)", "β (common slope)"),
        restrito = fmt_num(m$beta, 3L),
        ep = fmt_num(m$se_beta, 3L),
        wald = fmt_num(m$wald_beta, 2L),
        livre = paste0("e^−β̂ = ", fmt_num(m$or_acumulado, 2L), " [", fmt_num(m$or_ic[1L], 2L), "; ", fmt_num(m$or_ic[2L], 2L), "]"),
        stringsAsFactors = FALSE
      )

      cf_mqo <- stats::coef(summary(m$mqo))
      linha_mqo <- data.frame(
        parametro = tr("Inclinação MQO (códigos 1..K)", "OLS slope (codes 1..K)"),
        restrito = fmt_num(unname(cf_mqo[2L, 1L]), 3L),
        ep = fmt_num(unname(cf_mqo[2L, 2L]), 3L),
        wald = fmt_num(unname(cf_mqo[2L, 3L]^2), 2L),
        livre = tr("supõe distâncias iguais entre categorias", "assumes equal spacing across categories"),
        stringsAsFactors = FALSE
      )

      tab <- rbind(linhas_cortes, linha_beta, linha_mqo)
      names(tab) <- c(
        tr("Parâmetro", "Parameter"),
        tr("Estimativa", "Estimate"),
        tr("Erro-padrão", "Std. error"),
        tr("Wald (z²)", "Wald (z²)"),
        tr("Logits livres / razão de chances", "Unconstrained logits / odds ratio")
      )
      tabela_html(tab, classes = c("", "num", "num", "num", "leitura"))
    })
  })
}
