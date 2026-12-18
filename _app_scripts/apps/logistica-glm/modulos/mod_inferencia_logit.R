# =============================================================================
# Script:  mod_inferencia_logit.R (Aba 2: Inferência, ajuste e classificação)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-18
#
# Entrada:
#   - _app_scripts/apps/logistica-glm/modulos/dados.R
# Saída:
#   - UI e server da logística múltipla, perfil de log-verossimilhança
#     (Wald vs. LRT), deviance G², resíduos padronizados, paradoxo de Simpson
#     (UCBadmit), matriz de confusão, curva ROC, AUC e índice J de Youden
# =============================================================================

mod_inferencia_logit_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 315,
      shiny::radioButtons(
        ns("submodo"),
        tr("Foco da aba", "Tab focus"),
        choices = stats::setNames(
          c("inferencia", "roc"),
          c(
            tr("Logística múltipla, Wald e LRT", "Multiple logit, Wald & LRT"),
            tr("Classificação, corte e curva ROC", "Classification, cutoff & ROC curve")
          )
        ),
        selected = "inferencia"
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == 'inferencia'", ns("submodo")),
        shiny::selectInput(
          ns("fonte_inf"),
          tr("Conjunto de dados", "Dataset"),
          choices = stats::setNames(
            c("pena_morte", "ucbadmit", "simulacao"),
            c(
              tr("Pena de morte (A&F, Tab. 15.3)", "Death penalty (A&F, Table 15.3)"),
              tr("Admissões UC Berkeley (UCBadmit)", "UC Berkeley admissions (UCBadmit)"),
              tr("Simulação (X₁ contínuo + X₂ binário)", "Simulation (continuous X₁ + binary X₂)")
            )
          ),
          selected = "pena_morte"
        ),
        shiny::conditionalPanel(
          condition = sprintf("input['%s'] == 'ucbadmit'", ns("fonte_inf")),
          shiny::checkboxInput(
            ns("controlar_dept"),
            tr("Controlar por departamento (A–F)", "Control for department (A–F)"),
            value = TRUE
          )
        ),
        shiny::conditionalPanel(
          condition = sprintf("input['%s'] == 'simulacao'", ns("fonte_inf")),
          shiny::sliderInput(ns("n_inf"), tr("Tamanho da amostra (n)", "Sample size (n)"),
                             min = 60L, max = 500L, value = 240L, step = 20L),
          shiny::sliderInput(ns("b1_inf"), tr("Efeito de X₁ no logit (β₁)", "Effect of X₁ on logit (β₁)"),
                             min = -2.5, max = 2.5, value = 1.4, step = 0.2),
          shiny::sliderInput(ns("b2_inf"), tr("Efeito de X₂ binário no logit (β₂)", "Effect of binary X₂ on logit (β₂)"),
                             min = -3.0, max = 3.0, value = 1.6, step = 0.2),
          shiny::actionButton(ns("sortear_inf"), tr("Nova amostra", "New sample"), class = "btn-outline-primary w-100 mb-2")
        ),
        shiny::selectInput(
          ns("nivel_inf"),
          tr("Nível de confiança do IC", "CI confidence level"),
          choices = c("90%" = "0.90", "95%" = "0.95", "99%" = "0.99"),
          selected = "0.95"
        )
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == 'roc'", ns("submodo")),
        shiny::selectInput(
          ns("fonte_roc"),
          tr("Conjunto para classificar", "Dataset to classify"),
          choices = stats::setNames(
            c("cartao", "sim_bal", "sim_desbal"),
            c(
              tr("Cartão de crédito (A&F, Tab. 15.1)", "Credit card (A&F, Table 15.1)"),
              tr("Simulação balanceada (≈ 50% / 50%)", "Balanced simulation (≈ 50% / 50%)"),
              tr("Simulação desbalanceada (≈ 15% positivos)", "Imbalanced simulation (≈ 15% positive)")
            )
          ),
          selected = "sim_desbal"
        ),
        shiny::sliderInput(
          ns("corte"),
          tr("Ponto de corte (c)", "Classification cutoff (c)"),
          min = 0.05, max = 0.95, value = 0.50, step = 0.01
        ),
        shiny::actionButton(
          ns("aplicar_youden"),
          tr("Usar limiar ótimo de Youden", "Use optimal Youden cutoff"),
          class = "btn-outline-primary w-100"
        )
      )
    ),
    bslib::layout_columns(
      col_widths = c(3, 3, 3, 3),
      bslib::value_box(title = shiny::textOutput(ns("vb1_tit")), value = shiny::textOutput(ns("vb1_val")), theme = "primary"),
      bslib::value_box(title = shiny::textOutput(ns("vb2_tit")), value = shiny::textOutput(ns("vb2_val")), theme = "info"),
      bslib::value_box(title = shiny::textOutput(ns("vb3_tit")), value = shiny::textOutput(ns("vb3_val")), theme = "primary"),
      bslib::value_box(title = shiny::textOutput(ns("vb4_tit")), value = shiny::textOutput(ns("vb4_val")), theme = "info")
    ),
    bslib::card(
      bslib::card_header(shiny::textOutput(ns("tit_graf_inf"))),
      bslib::card_body(
        shiny::plotOutput(ns("grafico_inf"), height = "380px"),
        shiny::p(class = "text-muted small mb-0", shiny::textOutput(ns("nota_inf")))
      )
    ),
    bslib::card(
      bslib::card_header(shiny::textOutput(ns("tit_tab_inf"))),
      bslib::card_body(shiny::uiOutput(ns("tabela_inf")))
    ),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(
          shiny::p(tr(
            "Para testar H₀: βⱼ = 0 na regressão logística, Wald usa z² = (β̂ⱼ/EP)² ≈ χ²₁ (aproximação quadrática da log-verossimilhança em torno do EMV), enquanto o teste da razão de verossimilhanças (LRT) compara −2 log(ℓ₀/ℓ₁). Em amostras pequenas ou perto da fronteira, o LRT é mais confiável que Wald (Agresti e Finlay, seção 15.3; Casella e Berger, seção 10.3.1).",
            "To test H₀: βⱼ = 0 in logistic regression, Wald uses z² = (β̂ⱼ/SE)² ≈ χ²₁ (a quadratic approximation to the log-likelihood around the MLE), while the likelihood-ratio test (LRT) compares −2 log(ℓ₀/ℓ₁). In small samples or near the boundary, the LRT is more reliable than Wald (Agresti & Finlay, sec. 15.3; Casella & Berger, sec. 10.3.1)."
          )),
          shiny::p(tr(
            "No exemplo UCBadmit, a vantagem agregada dos homens (+14 p.p.) desaparece e muda ligeiramente de sinal ao controlar por departamento (paradoxo de Simpson; McElreath, seção 11.1.4). Mesmo sem termo de interação no logit, duas curvas paralelas na log-chance exibem interação implícita na escala de probabilidade por causa da compressão perto de 0 e 1 (McElreath, seção 10.2.2).",
            "In UCBadmit, the aggregate male advantage (+14 pp) disappears and slightly reverses once department is controlled (Simpson's paradox; McElreath, sec. 11.1.4). Even without an interaction term in the logit, parallel curves on the log-odds scale produce implicit interaction on the probability scale because of compression near 0 and 1 (McElreath, sec. 10.2.2)."
          )),
          shiny::p(tr(
            "Quando o foco é classificação, um corte fixo em 0,50 pode falhar sob classes desbalanceadas: a acurácia sozinha engana frente à classe majoritária. A curva ROC percorre todos os limiares (TPR × FPR), a AUC mede a discriminação global e o índice J = sensibilidade + especificidade − 1 indica o corte de equilíbrio (Youden, 1950; Yuksel e Aydede, cap. 10).",
            "When classification is the goal, a fixed 0.50 cutoff can perform poorly under class imbalance: accuracy alone misleads relative to the majority class. The ROC curve sweeps all cutoffs (TPR × FPR), AUC summarizes overall discrimination, and Youden's J = sensitivity + specificity − 1 marks the balanced cutoff (Youden, 1950; Yuksel & Aydede, ch. 10)."
          )),
          shiny::p(shiny::strong(tr("Experimente: ", "Try it: ")), tr(
            "em UCBadmit, desmarque e remarque \"Controlar por departamento\" para ver a inversão do coeficiente de gênero; depois mude para \"Classificação, corte e curva ROC\" na base desbalanceada e clique em \"Usar limiar ótimo de Youden\".",
            "in UCBadmit, toggle \"Control for department\" to watch the gender coefficient reverse; then switch to \"Classification, cutoff & ROC curve\" on the imbalanced dataset and click \"Use optimal Youden cutoff\"."
          ))
        )
      ),
      cartao_cuidados(
        tr("Cuidados", "Watch out"),
        stats::setNames(
          list(
            tr(
              "G² e X² avaliam o ajuste global apenas em tabelas agrupadas com contagens esperadas não muito pequenas (Agresti e Finlay, seção 15.7); com preditor contínuo e dados 0/1, compare modelos encaixados pela diferença de deviances.",
              "G² and X² assess global goodness of fit only in grouped tables with reasonably large expected counts (Agresti & Finlay, sec. 15.7); with continuous predictors and 0/1 data, compare nested models by deviance differences."
            ),
            tr(
              "Em UCBadmit, controlar por departamento estima o efeito direto (mediação G → D → A); mas, se habilidade não observada U influenciar escolha de departamento e admissão, D vira colisor (G → D ← U → A) e condicionar em D abre viés (McElreath, seção 11.1.4).",
              "In UCBadmit, controlling for department estimates the direct effect (mediation G → D → A); however, if unobserved ability U affects both department choice and admission, D becomes a collider (G → D ← U → A) and conditioning on D opens bias (McElreath, sec. 11.1.4)."
            ),
            tr(
              "O índice de Youden trata falso positivo e falso negativo com peso igual. Em políticas ou diagnósticos com custos assimétricos, escolha o corte pelos custos reais (Yuksel e Aydede, seção 10.4.10).",
              "Youden's index weights false positives and false negatives equally. In policy or diagnostic tasks with asymmetric costs, set the cutoff from actual error costs (Yuksel & Aydede, sec. 10.4.10)."
            )
          ),
          c(
            tr("Validade de G² e X²", "Validity of G² and X²"),
            tr("Mediação vs. colisor", "Mediation vs. collider"),
            tr("Custos de classificação", "Classification costs")
          )
        )
      )
    )
  )
}

mod_inferencia_logit_server <- function(id, modo) {
  shiny::moduleServer(id, function(input, output, session) {
    semente_rv <- shiny::reactiveVal(2026L)

    shiny::observeEvent(input$sortear_inf, {
      semente_rv(semente_rv() + 1L)
    })

    params_inf <- shiny::reactive({
      list(
        fonte = input$fonte_inf,
        controlar_dept = isTRUE(input$controlar_dept),
        n = input$n_inf,
        b1 = input$b1_inf,
        b2 = input$b2_inf,
        nivel = as.numeric(input$nivel_inf),
        semente = semente_rv()
      )
    }) |> shiny::debounce(200)

    res_inf <- shiny::reactive({
      p <- params_inf()
      shiny::req(p$fonte, is.finite(p$nivel))
      ajustar_aba2_inferencia(
        fonte = p$fonte,
        nivel = p$nivel,
        n_sim = if (is.finite(p$n)) p$n else 240L,
        b1 = if (is.finite(p$b1)) p$b1 else 1.4,
        b2 = if (is.finite(p$b2)) p$b2 else 1.6,
        controlar_dept = p$controlar_dept,
        semente = p$semente
      )
    })

    dados_roc_base <- shiny::reactive({
      f <- input$fonte_roc
      shiny::req(f)
      if (identical(f, "cartao")) {
        df <- expandir_binaria(dados_cartao_af())
        m <- stats::glm(y ~ x, family = stats::binomial, data = df)
        return(list(y = df$y, p_hat = stats::fitted(m)))
      }
      if (identical(f, "sim_bal")) {
        d <- simular_binaria(n = 400L, alpha = 0.0, beta = 1.6, sd_x = 1.0, semente = 1010L)
        m <- stats::glm(s ~ x, family = stats::binomial, data = d)
        return(list(y = d$s, p_hat = stats::fitted(m)))
      }
      d <- simular_binaria(n = 400L, alpha = -2.2, beta = 1.8, sd_x = 1.0, semente = 1020L)
      m <- stats::glm(s ~ x, family = stats::binomial, data = d)
      list(y = d$s, p_hat = stats::fitted(m))
    })

    corte_deb <- shiny::reactive(input$corte) |> shiny::debounce(150)

    res_roc <- shiny::reactive({
      b <- dados_roc_base()
      c_val <- corte_deb()
      shiny::req(is.finite(c_val))
      calcular_roc_classificacao(b$y, b$p_hat, corte = c_val)
    })

    shiny::observeEvent(input$aplicar_youden, {
      r <- res_roc()
      shiny::updateSliderInput(session, "corte", value = round(min(max(r$corte_youden, 0.05), 0.95), 2))
    })

    output$vb1_tit <- shiny::renderText({
      if (identical(input$submodo, "roc")) return("AUC (ROC)")
      tr("Wald (z²)", "Wald (z²)")
    })
    output$vb1_val <- shiny::renderText({
      if (identical(input$submodo, "roc")) return(fmt_num(res_roc()$auc, 3))
      fmt_num(res_inf()$wald_foco, 2)
    })
    output$vb2_tit <- shiny::renderText({
      if (identical(input$submodo, "roc")) return(tr("Acurácia vs. majoritária", "Accuracy vs. majority"))
      tr("Razão de veross. (LRT)", "Likelihood ratio (LRT)")
    })
    output$vb2_val <- shiny::renderText({
      if (identical(input$submodo, "roc")) {
        r <- res_roc()
        return(paste0(fmt_pct(r$acuracia, 1), " / ", fmt_pct(r$taxa_maj, 1)))
      }
      fmt_num(res_inf()$lrt_foco, 2)
    })
    output$vb3_tit <- shiny::renderText({
      if (identical(input$submodo, "roc")) return(tr("Sensibilidade / Especif.", "Sensitivity / Specif."))
      tr("Deviance G² (gl)", "Deviance G² (df)")
    })
    output$vb3_val <- shiny::renderText({
      if (identical(input$submodo, "roc")) {
        r <- res_roc()
        return(paste0(fmt_pct(r$sens, 1), " / ", fmt_pct(r$espec, 1)))
      }
      r <- res_inf()
      paste0(fmt_num(r$g2, 2), " (", r$gl_g2, ")")
    })
    output$vb4_tit <- shiny::renderText({
      if (identical(input$submodo, "roc")) return(tr("J de Youden (atual / máx)", "Youden's J (now / max)"))
      tr("Pseudo-R² de McFadden", "McFadden's pseudo-R²")
    })
    output$vb4_val <- shiny::renderText({
      if (identical(input$submodo, "roc")) {
        r <- res_roc()
        return(paste0(fmt_num(r$youden_atual, 3), " / ", fmt_num(r$youden_max, 3)))
      }
      fmt_num(res_inf()$mcfadden, 3)
    })

    output$tit_graf_inf <- shiny::renderText({
      if (identical(input$submodo, "roc")) {
        return(tr("Curva ROC e ponto de corte selecionado", "ROC curve and selected cutoff"))
      }
      r <- res_inf()
      if (identical(r$fonte, "ucbadmit")) {
        return(tr("UCBadmit: taxa observada vs. ajustada e perfil LRT vs. Wald", "UCBadmit: observed vs. fitted rate and LRT vs. Wald profile"))
      }
      if (identical(r$fonte, "simulacao")) {
        return(tr("Interação implícita em probabilidade e perfil LRT vs. Wald", "Implicit interaction in probability and LRT vs. Wald profile"))
      }
      tr("Perfil de log-verossimilhança: LRT exato vs. quadrática de Wald", "Log-likelihood profile: exact LRT vs. Wald quadratic")
    })

    output$tit_tab_inf <- shiny::renderText({
      if (identical(input$submodo, "roc")) {
        return(tr("Matriz de confusão (linhas = previsto, colunas = real)", "Confusion matrix (rows = predicted, columns = actual)"))
      }
      tr("Coeficientes, testes de Wald, razões de chances e ajuste", "Coefficients, Wald tests, odds ratios and fit")
    })

    output$grafico_inf <- shiny::renderPlot({
      m <- modo()
      pal <- paleta_modo(m)

      if (identical(input$submodo, "roc")) {
        r <- res_roc()
        pt_atual <- data.frame(fpr = r$fpr_c, tpr = r$tpr_c)
        pt_y <- r$roc_df[which.min(abs(r$roc_df$corte - r$corte_youden)), , drop = FALSE]
        return(
          ggplot2::ggplot(r$roc_df, ggplot2::aes(x = fpr, y = tpr)) +
            ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = pal$neutro, linewidth = 0.8) +
            ggplot2::geom_line(colour = pal$destaque, linewidth = 1.2) +
            ggplot2::geom_point(data = pt_y, ggplot2::aes(x = fpr, y = tpr),
                                colour = pal$referencia, size = 3.6, shape = 17) +
            ggplot2::geom_point(data = pt_atual, ggplot2::aes(x = fpr, y = tpr),
                                colour = pal$linha, fill = pal$destaque, shape = 21, size = 4.2, stroke = 1.2) +
            ggplot2::scale_x_continuous(limits = c(0, 1), labels = rotulos_eixo()) +
            ggplot2::scale_y_continuous(limits = c(0, 1), labels = rotulos_eixo()) +
            ggplot2::coord_fixed() +
            ggplot2::labs(
              title = paste0(tr("Curva ROC (AUC = ", "ROC curve (AUC = "), fmt_num(r$auc, 3), ")"),
              subtitle = com_cores(sprintf(
                tr("Círculo: corte c = %s | Triângulo {referencia}: Youden c* = %s",
                   "Circle: cutoff c = %s | {Referencia} triangle: Youden c* = %s"),
                fmt_num(r$corte, 2), fmt_num(r$corte_youden, 2)
              ), m),
              x = tr("1 - especificidade (FPR)", "1 - specificity (FPR)"),
              y = tr("Sensibilidade (TPR)", "Sensitivity (TPR)"),
              caption = tr("Diagonal: classificador aleatório (AUC = 0,5)", "Diagonal: random classifier (AUC = 0.5)")
            ) +
            tema_grafico(m)
        )
      }

      r <- res_inf()
      # Perfil de verossimilhança
      pf <- r$perfil_df
      pf_long <- rbind(
        data.frame(beta = pf$beta, stat = pf$lrt_curva, tipo = tr("Perfil LRT (-2 log LR)", "LRT profile (-2 log LR)")),
        data.frame(beta = pf$beta, stat = pf$wald_quad, tipo = tr("Quadrática de Wald", "Wald quadratic"))
      )
      cores_pf <- stats::setNames(c(pal$destaque, pal$referencia), unique(pf_long$tipo))

      if (identical(r$fonte, "ucbadmit")) {
        d <- r$tab_obs
        d$dept_g <- paste0(d$dept, " (", ifelse(d$homem == 1L, tr("H", "M"), tr("M", "F")), ")")
        d$dept_g <- factor(d$dept_g, levels = rev(d$dept_g))
        return(
          ggplot2::ggplot(d, ggplot2::aes(y = dept_g)) +
            ggplot2::geom_segment(
              ggplot2::aes(x = p_obs, xend = p_hat, yend = dept_g),
              colour = pal$neutro, linewidth = 0.9
            ) +
            ggplot2::geom_point(ggplot2::aes(x = p_obs, shape = tr("Observado", "Observed")),
                                colour = pal$destaque, size = 3.6) +
            ggplot2::geom_point(ggplot2::aes(x = p_hat, shape = tr("Ajustado", "Fitted")),
                                colour = pal$referencia, size = 3.6) +
            ggplot2::scale_shape_manual(values = stats::setNames(c(16, 17), c(tr("Observado", "Observed"), tr("Ajustado", "Fitted")))) +
            ggplot2::scale_x_continuous(limits = c(0, 1), labels = rotulos_eixo()) +
            ggplot2::labs(
              title = if (isTRUE(r$controlar_dept)) {
                tr("UCBadmit: ajuste controlando por departamento", "UCBadmit: fit controlling for department")
              } else {
                tr("UCBadmit: ajuste agregado (sem departamento)", "UCBadmit: aggregate fit (no department)")
              },
              subtitle = if (isTRUE(r$controlar_dept)) {
                tr("Taxas ajustadas acompanham cada departamento A–F; efeito de gênero fica próximo de zero",
                   "Fitted rates track departments A–F; gender effect moves close to zero")
              } else {
                sprintf(
                  tr("Diferença bruta H - M = +%s p.p. ignora a composição por departamento",
                     "Crude difference M - F = +%s pp ignores department composition"),
                  fmt_num(r$diff_bruta_pp, 1)
                )
              },
              x = tr("Taxa de admissão", "Admission rate"),
              y = NULL,
              shape = NULL,
              caption = tr("Fonte: McElreath (2020, Cap. 11.1.4)", "Source: McElreath (2020, Ch. 11.1.4)")
            ) +
            tema_grafico(m) +
            ggplot2::theme(legend.position = "bottom")
        )
      }

      if (identical(r$fonte, "simulacao")) {
        cv <- r$curvas
        cv$grp <- ifelse(cv$x2 == 1L, "X2 = 1", "X2 = 0")
        return(
          ggplot2::ggplot(cv, ggplot2::aes(x = x1, y = p_hat, colour = grp, linetype = grp)) +
            ggplot2::geom_line(linewidth = 1.15) +
            ggplot2::scale_colour_manual(values = c("X2 = 0" = pal$referencia, "X2 = 1" = pal$destaque)) +
            ggplot2::scale_linetype_manual(values = c("X2 = 0" = "dashed", "X2 = 1" = "solid")) +
            ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
            ggplot2::scale_y_continuous(limits = c(0, 1), labels = rotulos_eixo()) +
            ggplot2::labs(
              title = tr("Curvas paralelas no logit, distância variável em P", "Parallel in logit, varying gap in P"),
              subtitle = tr("Sem termo de interação, o efeito absoluto de X2 depende do nível de X1",
                            "With no interaction term, X2's absolute effect depends on X1"),
              x = expression(X[1]),
              y = tr("Probabilidade P(Y = 1 | X)", "Probability P(Y = 1 | X)"),
              colour = NULL, linetype = NULL,
              caption = tr("Compressão teto/piso (McElreath, seção 10.2.2)", "Ceiling/floor compression (McElreath, sec. 10.2.2)")
            ) +
            tema_grafico(m) +
            ggplot2::theme(legend.position = "bottom")
        )
      }

      # Pena de morte: perfil LRT vs. quadrática de Wald
      ggplot2::ggplot(pf_long, ggplot2::aes(x = beta, y = stat, colour = tipo, linetype = tipo)) +
        ggplot2::geom_hline(yintercept = stats::qchisq(0.95, 1), colour = pal$neutro, linetype = "dotted", linewidth = 0.8) +
        ggplot2::geom_vline(xintercept = 0, colour = pal$neutro, linetype = "dotted", linewidth = 0.8) +
        ggplot2::geom_line(linewidth = 1.15) +
        ggplot2::scale_colour_manual(values = cores_pf) +
        ggplot2::scale_linetype_manual(values = stats::setNames(c("solid", "dashed"), names(cores_pf))) +
        ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
        ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
        ggplot2::labs(
          title = tr("Perfil LRT vs. aproximação de Wald para o coeficiente", "LRT profile vs. Wald approximation for the coefficient"),
          subtitle = tr("Linha pontilhada horizontal: corte qui-quadrado (95%, gl = 1)",
                        "Dotted horizontal line: chi-squared cutoff (95%, df = 1)"),
          x = expression(beta[d]),
          y = tr("Estatística de teste", "Test statistic"),
          colour = NULL, linetype = NULL,
          caption = tr("Fonte: Agresti e Finlay (2009, Tab. 15.3)", "Source: Agresti & Finlay (2009, Table 15.3)")
        ) +
        tema_grafico(m) +
        ggplot2::theme(legend.position = "bottom")
    }, bg = "transparent", alt = function() {
      if (identical(input$submodo, "roc")) {
        sprintf(tr("Curva ROC com AUC igual a %s.", "ROC curve with AUC equal to %s."), fmt_num(res_roc()$auc, 3))
      } else {
        tr("Gráfico de inferência e ajuste da regressão logística múltipla.",
           "Inference and fit plot for multiple logistic regression.")
      }
    })

    output$nota_inf <- shiny::renderText({
      if (identical(input$submodo, "roc")) {
        r <- res_roc()
        return(sprintf(
          tr(
            "No corte c = %s: precisão = %s, acurácia balanceada = %s (base: %s positivos e %s negativos).",
            "At cutoff c = %s: precision = %s, balanced accuracy = %s (data: %s positive and %s negative)."
          ),
          fmt_num(r$corte, 2),
          if (is.finite(r$prec)) fmt_pct(r$prec, 1) else "—",
          fmt_pct(r$acuracia_bal, 1), r$n_pos, r$n_neg
        ))
      }
      r <- res_inf()
      sprintf_p(
        tr(
          "Teste global LRT = %s (gl = %s, p = %s) | Termo focal (%s): Wald = %s (p = %s) vs. LRT = %s (p = %s).",
          "Global LRT = %s (df = %s, p = %s) | Focal term (%s): Wald = %s (p = %s) vs. LRT = %s (p = %s)."
        ),
        fmt_num(r$lrt_global, 2), r$gl_global, fmt_p_app(r$p_lrt_global),
        r$termo_foco, fmt_num(r$wald_foco, 2), fmt_p_app(r$p_wald_foco),
        fmt_num(r$lrt_foco, 2), fmt_p_app(r$p_lrt_foco)
      )
    })

    output$tabela_inf <- shiny::renderUI({
      if (identical(input$submodo, "roc")) {
        r <- res_roc()
        mc <- data.frame(
          previsto = c(tr("Previsto = 1", "Predicted = 1"), tr("Previsto = 0", "Predicted = 0")),
          real1 = c(paste0(r$vp, " (VP)"), paste0(r$fn, " (FN)")),
          real0 = c(paste0(r$fp, " (FP)"), paste0(r$vn, " (VN)")),
          stringsAsFactors = FALSE
        )
        names(mc) <- c("", tr("Real = 1", "Actual = 1"), tr("Real = 0", "Actual = 0"))
        if (identical(idioma, "en")) {
          mc[[2]] <- c(paste0(r$vp, " (TP)"), paste0(r$fn, " (FN)"))
          mc[[3]] <- c(paste0(r$fp, " (FP)"), paste0(r$vn, " (TN)"))
        }
        return(tabela_html(mc, c("", "num", "num")))
      }

      r <- res_inf()
      cf <- r$coefs
      # Mostrar no máximo 8 linhas (em UCBadmit com departamentos, focar no intercepto + homem + resumo)
      cf_show <- if (nrow(cf) > 8L) cf[c(1L, 2L, 3L, 7L), ] else cf
      df_cf <- data.frame(
        termo = cf_show$termo,
        b = fmt_num(cf_show$b, 3),
        ep = fmt_num(cf_show$se, 3),
        z = fmt_num(cf_show$z, 2),
        wald = fmt_num(cf_show$wald, 2),
        p = fmt_p_app(cf_show$p_wald),
        or = fmt_num(cf_show$or, 3),
        ic = purrr::map2_chr(cf_show$ic_inf, cf_show$ic_sup, \(a, b) fmt_ic(a, b, 2)),
        stringsAsFactors = FALSE
      )
        df_cf$termo <- ifelse(df_cf$termo == "(Intercept)", tr("Intercepto", "Intercept"), df_cf$termo)
        df_cf$termo <- ifelse(df_cf$termo == "homem", tr("Homem (1 vs. 0)", "Male (1 vs. 0)"), df_cf$termo)
        df_cf$termo <- ifelse(df_cf$termo == "d", tr("Réu branco (d = 1)", "White defendant (d = 1)"), df_cf$termo)
        df_cf$termo <- ifelse(df_cf$termo == "v", tr("Vítima branca (v = 1)", "White victim (v = 1)"), df_cf$termo)
      names(df_cf) <- c(
        tr("Termo", "Term"), "B", tr("EP", "SE"), "z", "Wald", "p",
        "Exp(B)", tr("IC Exp(B)", "Exp(B) CI")
      )

      extras <- NULL
      if (identical(r$fonte, "pena_morte")) {
        to <- r$tab_obs
        df_aj <- data.frame(
          grupo = to$grupo,
          sim = as.character(to$sim),
          nao = as.character(to$nao),
          p_obs = fmt_num(to$p_obs, 3),
          p_hat = fmt_num(to$p_hat, 3),
          esp = fmt_num(to$esp_sim, 1),
          res = fmt_num(to$res_pad, 2),
          stringsAsFactors = FALSE
        )
        names(df_aj) <- c(tr("Réu / Vítima", "Defendant / Victim"), tr("Sim", "Yes"), tr("Não", "No"),
                          tr("p obs.", "Obs. p"), tr("p̂", "p̂"), tr("Esp. sim", "Exp. yes"), tr("Res. pad.", "Std. res."))
        extras <- shiny::tagList(
          shiny::p(class = "text-muted small mt-3 mb-1",
                   sprintf_p(tr("Ajuste da tabela (gl = %s): G² = %s (p = %s), X² = %s (p = %s).",
                                "Table fit (df = %s): G² = %s (p = %s), X² = %s (p = %s)."),
                             r$gl_g2, fmt_num(r$g2, 3), fmt_p_app(r$p_g2),
                             fmt_num(r$x2, 3), fmt_p_app(r$p_x2))),
          tabela_html(df_aj, c("", "num", "num", "num", "num", "num", "num"))
        )
      }
      shiny::tagList(
        tabela_html(df_cf, c("", "num", "num", "num", "num", "num", "num", "num")),
        extras
      )
    })
  })
}
