# =============================================================================
# Script:  mod_multinomial.R (Aba 2: Resposta multinomial e softmax)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-29 (v0.3)
#
# Entrada:
#   - _app_scripts/apps/ordinais-selecao/modulos/dados.R
# Saída:
#   - UI e server da regressão multinomial (Agresti e Finlay Ex. 15.7 com
#     equivalência Poisson, atributo do indivíduo e atributo da alternativa)
# =============================================================================

mod_multinomial_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 320,
      shiny::selectInput(
        ns("tipo_pred"),
        tr("Cenário / especificação", "Scenario / specification"),
        choices = stats::setNames(
          c("vida_af", "ind", "alt"),
          c(
            tr("Vida após a morte (Agresti e Finlay, Tab. 15.9)", "Belief in afterlife (Agresti & Finlay, Tab. 15.9)"),
            tr("Simulação: atributo do indivíduo (s_ik = α_k + β_k x_i)", "Simulation: individual attribute (s_ik = α_k + β_k x_i)"),
            tr("Simulação: atributo da alternativa (s_ik = α_k + β x_ik)", "Simulation: alternative attribute (s_ik = α_k + β x_ik)")
          )
        ),
        selected = "vida_af"
      ),
      shiny::selectInput(
        ns("ref_cat"),
        tr("Categoria de referência (pivô)", "Reference category (pivot)"),
        choices = stats::setNames(
          c(1L, 2L, 3L),
          c(
            tr("1: Sim / Categoria A", "1: Yes / Category A"),
            tr("2: Indeciso / Categoria B", "2: Undecided / Category B"),
            tr("3: Não / Categoria C", "3: No / Category C")
          )
        ),
        selected = 3L
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] != 'vida_af'", ns("tipo_pred")),
        shiny::sliderInput(
          ns("n_obs"),
          tr("Tamanho da amostra (n)", "Sample size (n)"),
          min = 120L, max = 600L, value = 360L, step = 60L
        )
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == 'ind'", ns("tipo_pred")),
        shiny::sliderInput(
          ns("beta1"),
          tr("β verdadeiro: A vs. C", "True β: A vs. C"),
          min = -2.2, max = 2.2, value = -1.4, step = 0.1
        ),
        shiny::sliderInput(
          ns("beta2"),
          tr("β verdadeiro: B vs. C", "True β: B vs. C"),
          min = -2.2, max = 2.2, value = 0.9, step = 0.1
        )
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == 'alt'", ns("tipo_pred")),
        shiny::sliderInput(
          ns("beta_attr"),
          tr("β comum do atributo (alternativa)", "Common attribute β (alternative)"),
          min = -2.0, max = 2.5, value = 1.2, step = 0.1
        ),
        shiny::selectInput(
          ns("alt_foco"),
          tr("Alternativa variada no gráfico", "Alternative varied in plot"),
          choices = stats::setNames(c(1L, 2L, 3L), c("A (1)", "B (2)", "C (3)")),
          selected = 1L
        )
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] != 'vida_af'", ns("tipo_pred")),
        shiny::actionButton(
          ns("sortear"),
          tr("Nova amostra", "New sample"),
          class = "btn-outline-primary w-100 mt-1"
        )
      )
    ),
    bslib::layout_columns(
      col_widths = c(4, 4, 4),
      bslib::value_box(
        title = tr("Log-verossimilhança", "Log-likelihood"),
        value = shiny::textOutput(ns("vb_ll")),
        theme = "primary"
      ),
      bslib::value_box(
        title = shiny::textOutput(ns("lbl_vb_lrt")),
        value = shiny::textOutput(ns("vb_lrt")),
        theme = "info"
      ),
      bslib::value_box(
        title = shiny::textOutput(ns("lbl_vb_r2")),
        value = shiny::textOutput(ns("vb_r2")),
        theme = "primary"
      )
    ),
    bslib::card(
      bslib::card_header(tr("Probabilidades previstas pela função softmax (soma = 1)", "Predicted probabilities via softmax (sum = 1)")),
      bslib::card_body(
        shiny::plotOutput(ns("grafico_mult"), height = "370px"),
        shiny::p(class = "text-muted small mb-0", shiny::textOutput(ns("nota_mult")))
      )
    ),
    bslib::card(
      bslib::card_header(tr("Coeficientes estimados em relação à categoria de referência", "Estimated coefficients relative to the reference category")),
      bslib::card_body(shiny::uiOutput(ns("tabela_mult")))
    ),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(
          shiny::p(tr(
            "Quando a resposta nominal tem K ≥ 3 categorias sem ordem natural, Agresti e Finlay (2009, seção 15.5) pareiam cada categoria com uma categoria de referência c: log[P(Y = j)/P(Y = c)] = αⱼ + x'βⱼ para j ≠ c. De forma equivalente, Gelman et al. (2013, seção 16.6) e McElreath (2020, seção 11.3) escrevem o vetor de probabilidades por meio da função softmax pₖ = exp(sₖ)/Σⱼ exp(sⱼ), fixando o escore do pivô s_c = 0 para garantir identificabilidade.",
            "When a nominal outcome has K ≥ 3 unordered categories, Agresti and Finlay (2009, sec. 15.5) pair each option with a baseline category c: log[P(Y = j)/P(Y = c)] = αⱼ + x'βⱼ for j ≠ c. Equivalently, Gelman et al. (2013, sec. 16.6) and McElreath (2020, sec. 11.3) express the probability vector through the softmax function pₖ = exp(sₖ)/Σⱼ exp(sⱼ), fixing the pivot score s_c = 0 for identifiability."
          )),
          shiny::p(tr(
            "A escolha da especificação acompanha a origem da variável explicativa: quando o atributo descreve o indivíduo (como sexo e raça no Exemplo 15.7 de Agresti e Finlay, Tabela 15.9, ou renda familiar em McElreath, seção 11.3.2), cada equação possui seu próprio vetor βⱼ e o teste de um preditor avalia conjuntamente os K − 1 coeficientes (gl = K − 1, Casella e Berger, 2002, Teorema 10.3.3). Por outro lado, quando o atributo varia entre as alternativas disponíveis para cada decisor (como custo de transporte ou salário esperado por carreira no logit condicional de McFadden, 1974, e McElreath, seção 11.3.1), um único coeficiente β multiplica x_ik em todas as opções.",
            "Model specification follows the level at which predictors vary: when covariates describe the individual (such as sex and race in Agresti and Finlay's Example 15.7, Table 15.9, or family income in McElreath, sec. 11.3.2), each equation carries its own vector βⱼ and testing a predictor evaluates all K − 1 slopes jointly (df = K − 1, Casella and Berger, 2002, Theorem 10.3.3). On the other hand, when attributes vary across alternatives for each chooser (such as travel cost or expected career earnings in McFadden's 1974 conditional logit and McElreath, sec. 11.3.1), a single slope β multiplies x_ik across all options."
          )),
          shiny::p(shiny::strong(tr("Experimente: ", "Try it: ")), tr(
            "(1) nos dados de vida após a morte, mude o pivô de \"Não (3)\" para \"Indeciso (2)\": a equação Sim vs. Indeciso passa a exibir diretamente 1,712 + 0,313·fem − 0,071·negra (a diferença exata entre as duas equações da Tabela 15.10; o livro imprime 0,314 ao subtrair 0,419 − 0,105 arredondados na p. 502), sem alterar log L, G² ou o gráfico; e (2) na simulação do indivíduo, ajuste β(A vs. C) = 0,5 e β(B vs. C) = 1,8 para comprovar que P(Y = A | X) pode cair em X alto mesmo com β₁ > 0.",
            "(1) on the afterlife data, switch the pivot from \"No (3)\" to \"Undecided (2)\": the Yes vs. Undecided row directly displays 1.712 + 0.313·fem − 0.071·black (the exact difference between Table 15.10's two equations; the book prints 0.314 from rounded 0.419 − 0.105 on p. 502), leaving log L, G² and the plot unchanged; and (2) in the individual simulation, set β(A vs. C) = 0.5 and β(B vs. C) = 1.8 to verify that P(Y = A | X) can fall at high X even when β₁ > 0."
          ))
        )
      ),
      cartao_cuidados(
        tr("Cuidados", "Watch out"),
        stats::setNames(
          list(
            tr(
              "um β̂ⱼ > 0 indica apenas que a razão P(Y = j)/P(Y = c) cresce com X; se outra alternativa crescer mais depressa, a probabilidade absoluta P(Y = j | X) pode diminuir (McElreath, 2020, seção 11.3.2).",
              "a positive β̂ⱼ only means the ratio P(Y = j)/P(Y = c) rises with X; if another option grows faster, the absolute probability P(Y = j | X) can actually decrease (McElreath, 2020, sec. 11.3.2)."
            ),
            tr(
              "o logit multinomial/condicional padrão impõe Independência de Alternativas Irrelevantes (IIA, McFadden, 1974): as chances de uma opção em relação a outra, P(Y = j)/P(Y = k), não mudam quando uma terceira alternativa substituta entra no conjunto.",
              "standard multinomial/conditional logit imposes Independence of Irrelevant Alternatives (IIA, McFadden, 1974): the odds of one option versus another, P(Y = j)/P(Y = k), do not change when a close third substitute enters the choice set."
            ),
            tr(
              "em tabelas de contingência, a verossimilhança multinomial coincide com um GLM log-linear de Poisson condicionado aos totais de grupo (Agresti e Finlay, seções 15.6–15.7; Gelman et al., seção 16.6, eq. 16.14; McElreath, seção 11.3.3), propriedade verificada numericamente na nota abaixo.",
              "on contingency tables, the multinomial likelihood equals a Poisson loglinear GLM conditioned on group totals (Agresti and Finlay, secs. 15.6–15.7; Gelman et al., sec. 16.6, eq. 16.14; McElreath, sec. 11.3.3), verified numerically in the note below."
            )
          ),
          c(
            tr("Sinal de β̂ⱼ vs. probabilidade", "Sign of β̂ⱼ vs. probability"),
            tr("Hipótese IIA", "IIA assumption"),
            tr("Equivalência Multinomial–Poisson", "Multinomial–Poisson equivalence")
          )
        )
      )
    )
  )
}

mod_multinomial_server <- function(id, modo) {
  shiny::moduleServer(id, function(input, output, session) {
    gatilho <- shiny::reactiveVal(0L)
    shiny::observeEvent(input$sortear, {
      gatilho(gatilho() + 1L)
    })

    n_deb <- shiny::debounce(shiny::reactive(input$n_obs), 200)
    b1_deb <- shiny::debounce(shiny::reactive(input$beta1), 200)
    b2_deb <- shiny::debounce(shiny::reactive(input$beta2), 200)
    ba_deb <- shiny::debounce(shiny::reactive(input$beta_attr), 200)

    base_lat <- shiny::reactive({
      gatilho()
      gerar_base_multinomial(n_max = 600L)
    })

    res_mult <- shiny::reactive({
      ref <- as.integer(input$ref_cat)
      tipo <- input$tipo_pred
      shiny::req(is.finite(ref), tipo %in% c("vida_af", "ind", "alt"))

      if (identical(tipo, "vida_af")) {
        mod <- ajustar_vida_apos_morte_af(ref = ref)
        list(tipo = tipo, mod = mod)
      } else {
        n <- n_deb()
        shiny::req(is.finite(n))
        x_grid <- seq(-2.8, 2.8, length.out = 140L)

        if (identical(tipo, "ind")) {
          b1 <- b1_deb(); b2 <- b2_deb()
          shiny::req(is.finite(b1), is.finite(b2))
          sim <- construir_dados_multinomial_ind(base_lat(), n = as.integer(n), beta1 = b1, beta2 = b2)
          mod <- ajustar_multinomial_ind(sim$df$x, sim$df$y, ref = ref)
          pred <- predizer_multinomial_ind(mod, x_grid)
          list(tipo = tipo, df = sim$df, mod = mod, pred = pred)
        } else {
          ba <- ba_deb()
          alt_foco <- as.integer(input$alt_foco)
          shiny::req(is.finite(ba), is.finite(alt_foco))
          sim <- construir_dados_multinomial_alt(base_lat(), n = as.integer(n), beta_attr = ba)
          mod <- ajustar_multinomial_alt(sim$x_alt, sim$df$y, ref = ref)
          pred <- predizer_multinomial_alt(mod, x_grid, alt_foco = alt_foco)
          list(tipo = tipo, df = sim$df, mod = mod, pred = pred, alt_foco = alt_foco)
        }
      }
    })

    output$lbl_vb_lrt <- shiny::renderText({
      if (identical(input$tipo_pred, "vida_af")) {
        tr("RV do sexo (gl = 2)", "Sex LR test (df = 2)")
      } else {
        tr("LRT conjunto (valor-p)", "Joint LRT (p-value)")
      }
    })

    output$lbl_vb_r2 <- shiny::renderText({
      if (identical(input$tipo_pred, "vida_af")) {
        tr("Deviance G² (ajuste, gl = 2)", "Deviance G² (fit, df = 2)")
      } else {
        tr("Pseudo-R² (McFadden)", "Pseudo-R² (McFadden)")
      }
    })

    output$vb_ll <- shiny::renderText({
      fmt_num(res_mult()$mod$log_lik, 2L)
    })

    output$vb_lrt <- shiny::renderText({
      r <- res_mult()
      if (identical(r$tipo, "vida_af")) {
        paste0(fmt_num(r$mod$lrt_sexo, 2L), " (", sprintf_p(r$mod$p_sexo), ")")
      } else {
        paste0(fmt_num(r$mod$lrt, 2L), " (", sprintf_p(r$mod$p_lrt), ")")
      }
    })

    output$vb_r2 <- shiny::renderText({
      r <- res_mult()
      if (identical(r$tipo, "vida_af")) {
        paste0(fmt_num(r$mod$g2, 3L), " (p = ", fmt_num(r$mod$p_g2, 3L), ")")
      } else {
        fmt_num(r$mod$pseudo_r2, 3L)
      }
    })

    output$grafico_mult <- shiny::renderPlot({
      r <- res_mult()
      m <- modo()
      pal <- paleta_modo(m)
      cores <- cores_viridis(3L, modo = m)

      if (identical(r$tipo, "vida_af")) {
        rot_cats <- c(tr("Sim (1)", "Yes (1)"), tr("Indeciso (2)", "Undecided (2)"), tr("Não (3)", "No (3)"))
        pg <- r$mod$probs_grupos
        df_b <- data.frame(
          grupo = factor(rep(pg$grupo, times = 3L), levels = pg$grupo),
          cat = factor(rep(rot_cats, each = 4L), levels = rot_cats),
          previsto = c(pg$p1, pg$p2, pg$p3),
          observado = c(pg$o1, pg$o2, pg$o3)
        )

        ggplot2::ggplot(df_b, ggplot2::aes(x = grupo, y = previsto, fill = cat)) +
          ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.75), width = 0.65, alpha = 0.88) +
          ggplot2::geom_point(
            ggplot2::aes(y = observado, group = cat),
            position = ggplot2::position_dodge(width = 0.75),
            shape = 21, size = 2.6, stroke = 0.9, fill = pal$fundo, color = pal$linha,
            show.legend = FALSE
          ) +
          ggplot2::scale_fill_manual(values = cores, name = tr("Resposta", "Response")) +
          ggplot2::scale_y_continuous(limits = c(0, 0.88), labels = rotulos_eixo()) +
          ggplot2::labs(
            title = tr("Vida após a morte por raça e sexo",
                       "Belief in afterlife by race and sex"),
            subtitle = sprintf(
              tr("Probabilidades invariantes ao pivô | Barras: previstas | Círculos: observadas | Pivô: %s",
                 "Pivot-invariant probabilities | Bars: fitted | Circles: observed | Table pivot: %s"),
              rot_cats[r$mod$ref]
            ),
            x = NULL,
            y = "P(Y = k | X)"
          ) +
          tema_grafico(m) +
          ggplot2::theme(legend.position = "bottom")
      } else {
        rot_cats <- c("A (1)", "B (2)", "C (3)")
        df_plot <- data.frame(
          x = rep(r$pred$x, times = 3L),
          prob = c(r$pred$p1, r$pred$p2, r$pred$p3),
          cat = factor(rep(rot_cats, each = nrow(r$pred)), levels = rot_cats)
        )

        eixo_x <- if (identical(r$tipo, "ind")) {
          tr("Atributo do indivíduo (X)", "Individual attribute (X)")
        } else {
          sprintf(
            tr("Atributo da alternativa %s (demais fixas em 0)", "Attribute of alternative %s (others fixed at 0)"),
            rot_cats[r$alt_foco]
          )
        }

        ggplot2::ggplot(df_plot, ggplot2::aes(x = x, y = prob, color = cat)) +
          ggplot2::geom_line(linewidth = 1.2) +
          ggplot2::scale_color_manual(values = cores, name = tr("Categoria", "Category")) +
          ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
          ggplot2::scale_y_continuous(limits = c(0, 1), labels = rotulos_eixo()) +
          ggplot2::labs(
            title = tr("Probabilidades multinomiais por categoria",
                       "Multinomial probabilities by category"),
            subtitle = sprintf(
              tr("Invariantes ao pivô da tabela (%s) | Soma das 3 curvas = 1 em todo X",
                 "Invariant to table pivot (%s) | Sum of the 3 curves = 1 at every X"),
              rot_cats[r$mod$ref]
            ),
            x = eixo_x,
            y = "P(Y = k | X)"
          ) +
          tema_grafico(m) +
          ggplot2::theme(legend.position = "bottom")
      }
    }, bg = "transparent", alt = shiny::reactive({
      if (identical(input$tipo_pred, "vida_af")) {
        tr("Gráfico de barras de probabilidades multinomiais previstas e observadas de crença em vida após a morte.",
           "Bar chart of fitted and observed multinomial probabilities for belief in the afterlife.")
      } else {
        tr("Curvas de probabilidade multinomial softmax para três categorias A, B e C.",
           "Multinomial softmax probability curves for three categories A, B and C.")
      }
    }))

    output$nota_mult <- shiny::renderText({
      r <- res_mult()
      if (identical(r$tipo, "vida_af")) {
        sprintf(
          tr(
            "Agresti e Finlay, Ex. 15.7 (n = %d) | RV sexo = %s (gl = 2, %s) | RV raça = %s (gl = 2, %s) | Qualidade do ajuste: G² = %s, X² = %s (gl = 2) | Equivalência GLM Poisson log-linear: G²_Pois = %s, diferença máxima nas frequências esperadas = %s.",
            "Agresti & Finlay, Ex. 15.7 (n = %d) | Sex LR = %s (df = 2, %s) | Race LR = %s (df = 2, %s) | Goodness of fit: G² = %s, X² = %s (df = 2) | Poisson loglinear GLM equivalence: G²_Pois = %s, max fitted-count difference = %s."
          ),
          r$mod$n,
          fmt_num(r$mod$lrt_sexo, 2L), sprintf_p(r$mod$p_sexo),
          fmt_num(r$mod$lrt_raca, 2L), sprintf_p(r$mod$p_raca),
          fmt_num(r$mod$g2, 3L), fmt_num(r$mod$x2, 3L),
          fmt_num(r$mod$g2_poisson, 3L), fmt_num(r$mod$diff_max_fe_pois, 6L)
        )
      } else {
        cont <- tabulate(r$df$y, nbins = 3L)
        sprintf(
          tr(
            "Frequências na amostra (n = %d): A = %d | B = %d | C = %d.",
            "Sample counts (n = %d): A = %d | B = %d | C = %d."
          ),
          nrow(r$df), cont[1L], cont[2L], cont[3L]
        )
      }
    })

    output$tabela_mult <- shiny::renderUI({
      r <- res_mult()

      if (identical(r$tipo, "vida_af")) {
        rot_cats <- c(tr("Sim (1)", "Yes (1)"), tr("Indeciso (2)", "Undecided (2)"), tr("Não (3)", "No (3)"))
        ref_nm <- rot_cats[r$mod$ref]
        tb <- r$mod$tabela
        tab <- data.frame(
          equacao = paste0(rot_cats[tb$categoria], " vs. ", ref_nm),
          alfa = paste0(fmt_num(tb$alpha, 3L), " (", fmt_num(tb$se_alpha, 3L), ")"),
          b_fem = paste0(fmt_num(tb$b_fem, 3L), " (", fmt_num(tb$se_fem, 3L), ")"),
          or_fem = fmt_num(exp(tb$b_fem), 2L),
          b_negra = paste0(fmt_num(tb$b_negra, 3L), " (", fmt_num(tb$se_negra, 3L), ")"),
          or_negra = fmt_num(exp(tb$b_negra), 2L),
          stringsAsFactors = FALSE
        )
        names(tab) <- c(
          tr("Equação (log-chances)", "Equation (log-odds)"),
          tr("α̂ (EP)", "α̂ (SE)"),
          tr("β̂ feminino (EP)", "β̂ female (SE)"),
          tr("e^β̂ fem.", "e^β̂ fem."),
          tr("β̂ negra (EP)", "β̂ black (SE)"),
          tr("e^β̂ negra", "e^β̂ black")
        )
        return(tabela_html(tab, classes = c("", "num", "num", "num", "num", "num")))
      }

      rot_cats <- c("A (1)", "B (2)", "C (3)")
      ref_nm <- rot_cats[r$mod$ref]

      if (identical(r$tipo, "ind")) {
        tab <- data.frame(
          equacao = paste0(rot_cats[r$mod$tabela$categoria], " vs. ", ref_nm),
          alfa = purrr::map_chr(r$mod$tabela$alpha, \(v) fmt_num(v, 3L)),
          se_alfa = purrr::map_chr(r$mod$tabela$se_alpha, \(v) fmt_num(v, 3L)),
          beta = purrr::map_chr(r$mod$tabela$beta, \(v) fmt_num(v, 3L)),
          se_beta = purrr::map_chr(r$mod$tabela$se_beta, \(v) fmt_num(v, 3L)),
          or = purrr::map_chr(exp(r$mod$tabela$beta), \(v) fmt_num(v, 2L)),
          stringsAsFactors = FALSE
        )
        names(tab) <- c(
          tr("Equação (log-chances)", "Equation (log-odds)"),
          "α̂", tr("EP(α̂)", "SE(α̂)"), "β̂", tr("EP(β̂)", "SE(β̂)"), "e^β̂"
        )
        tabela_html(tab, classes = c("", "num", "num", "num", "num", "num"))
      } else {
        tab <- data.frame(
          termo = c(
            paste0("α (", rot_cats[r$mod$outras[1L]], " vs. ", ref_nm, ")"),
            paste0("α (", rot_cats[r$mod$outras[2L]], " vs. ", ref_nm, ")"),
            tr("β (comum às alternativas)", "β (common across alternatives)")
          ),
          est = c(fmt_num(r$mod$alfa[1L], 3L), fmt_num(r$mod$alfa[2L], 3L), fmt_num(r$mod$beta, 3L)),
          ep = c(fmt_num(r$mod$se_alfa[1L], 3L), fmt_num(r$mod$se_alfa[2L], 3L), fmt_num(r$mod$se_beta, 3L)),
          stringsAsFactors = FALSE
        )
        names(tab) <- c(tr("Parâmetro", "Parameter"), tr("Estimativa", "Estimate"), tr("Erro-padrão", "Std. error"))
        tabela_html(tab, classes = c("", "num", "num"))
      }
    })
  })
}
