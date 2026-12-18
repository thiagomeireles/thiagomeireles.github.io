# =============================================================================
# Script:  mod_alem_multipla.R (Aba 4: Para ir além — Dummies/Chow, HC, DAG, Ridge)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-18
#
# Entrada:
#   - _app_scripts/apps/regressao-multipla/modulos/dados.R
# Saída:
#   - UI e server do módulo avançado (variáveis qualitativas e teste de Chow,
#     erros-padrão robustos HC0-HC3, maus controles/colisores e seleção vs Ridge)
# =============================================================================

mod_alem_multipla_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 310,
      shiny::radioButtons(
        ns("topico"),
        tr("Tópico avançado", "Advanced topic"),
        choices = stats::setNames(
          c("chow", "hc", "dag", "ridge"),
          c(
            tr("Dummies, interações e teste de Chow", "Dummies, interactions & Chow test"),
            tr("Erros-padrão robustos (HC₀–HC₃)", "Robust standard errors (HC₀–HC₃)"),
            tr("Bons controles, maus controles e colisor", "Good controls, bad controls & collider"),
            tr("Seleção automática vs. regularização Ridge", "Stepwise selection vs. Ridge shrinkage")
          )
        ),
        selected = "chow"
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == 'chow'", ns("topico")),
        shiny::sliderInput(ns("diff_int"), tr("Diferença de intercepto (δ₀)", "Intercept shift (δ₀)"), min = 0.0, max = 3.0, value = 1.5, step = 0.2),
        shiny::sliderInput(ns("diff_inc"), tr("Diferença de inclinação (δ₁)", "Slope difference (δ₁)"), min = -1.5, max = 1.5, value = 0.8, step = 0.2)
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == 'hc'", ns("topico")),
        shiny::sliderInput(ns("hetero"), tr("Força da heterocedasticidade", "Heteroskedasticity strength"), min = 0.0, max = 2.5, value = 1.5, step = 0.25)
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == 'dag'", ns("topico")),
        shiny::radioButtons(
          ns("tipo_dag"),
          tr("Estrutura causal simulada", "Simulated causal structure"),
          choices = stats::setNames(
            c("bom", "mau_pos_trat", "colisor"),
            c(
              tr("Confundidor pré-tratamento (bom controle)", "Pre-treatment confounder (good control)"),
              tr("Variável pós-tratamento (mau controle)", "Post-treatment variable (bad control)"),
              tr("Colisor D → K ← Y (abre caminho espúrio)", "Collider D → K ← Y (opens spurious path)")
            )
          ),
          selected = "mau_pos_trat"
        )
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == 'ridge'", ns("topico")),
        shiny::sliderInput(ns("lambda"), tr("Penalização Ridge (λ)", "Ridge penalty (λ)"), min = 0.0, max = 30.0, value = 8.0, step = 1.0)
      )
    ),
    bslib::card(
      bslib::card_header(shiny::textOutput(ns("titulo_alem"))),
      bslib::card_body(shiny::plotOutput(ns("grafico_alem"), height = "360px"))
    ),
    bslib::card(
      bslib::card_header(tr("Resultados comparados", "Compared results")),
      bslib::card_body(shiny::uiOutput(ns("tabela_alem")))
    ),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(
          shiny::p(tr(
            "Variáveis qualitativas entram com g − 1 dummies (evitando a armadilha da dummy), e o teste de Chow verifica se intercepto e inclinação diferem em conjunto entre os grupos: F = {[SSR_P − (SSR₁ + SSR₂)] / (k + 1)} / {(SSR₁ + SSR₂) / [n − 2(k + 1)]}, aqui com k = 1 (Wooldridge, seção 7.4, eq. 7.24; Agresti e Finlay, cap. 13). O teste supõe a mesma variância do erro nos dois grupos. Sob heterocedasticidade, os erros-padrão HC₀–HC₃ mantêm a inferência assintoticamente válida sem exigir WLS; em amostras pequenas, HC₂ e HC₃ corrigem o viés para baixo de HC₀ nos pontos de alavancagem alta (Wooldridge, seção 8.2; Angrist e Pischke, seção 8.1).",
            "Qualitative attributes enter via g − 1 dummies (avoiding the dummy variable trap), and the Chow test checks whether intercept and slope differ jointly across groups: F = {[SSR_P − (SSR₁ + SSR₂)] / (k + 1)} / {(SSR₁ + SSR₂) / [n − 2(k + 1)]}, here with k = 1 (Wooldridge, sec. 7.4, eq. 7.24; Agresti & Finlay, ch. 13). The test assumes the same error variance in both groups. Under heteroskedasticity, HC₀–HC₃ standard errors keep inference asymptotically valid without requiring WLS; in small samples, HC₂ and HC₃ correct the downward bias of HC₀ at high-leverage points (Wooldridge, sec. 8.2; Angrist & Pischke, sec. 8.1)."
          )),
          shiny::p(tr(
            "Na escolha de controles, o momento importa: bons controles são fixados antes do tratamento; maus controles são eles próprios desfechos do tratamento (Angrist e Pischke, seção 3.2.3). Nos três cenários D é sorteado e o efeito verdadeiro é 1. No pós-tratamento, M depende de D e de um fator não observado U que também afeta Y; controlar M abre o caminho D → M ← U → Y e enviesa a estimativa mesmo com D aleatorizado (Angrist e Pischke, seção 3.2.3; McElreath, seção 6.3.2). No colisor, K é consequência de D e de Y (McElreath, seção 6.3).",
            "When choosing controls, timing matters: good controls are fixed before treatment; bad controls are themselves outcomes of the treatment (Angrist & Pischke, sec. 3.2.3). In all three scenarios D is randomized and the true effect is 1. In the post-treatment case, M depends on D and on an unobserved factor U that also affects Y; controlling for M opens the path D → M ← U → Y and biases the estimate even with randomized D (Angrist & Pischke, sec. 3.2.3; McElreath, sec. 6.3.2). In the collider case, K is a consequence of both D and Y (McElreath, sec. 6.3)."
          )),
          shiny::p(tr(
            "Com muitos regressores, a eliminação backward decide cada passo pelo maior valor-p de um conjunto de testes; os valores-p do modelo final parecem menores do que são e os intervalos ficam estreitos demais (Agresti e Finlay, seção 14.1). Ridge não descarta variáveis: encolhe todos os coeficientes em direção a zero, trocando um pouco de viés por menos variância.",
            "With many regressors, backward elimination decides each step by the largest p-value in a set of tests; the final model's p-values look smaller than they are and its intervals are too narrow (Agresti & Finlay, sec. 14.1). Ridge drops no variable: it shrinks all coefficients toward zero, trading a little bias for less variance."
          ))
        )
      ),
      cartao_cuidados(
        tr("Cuidados", "Watch out"),
        stats::setNames(
          list(
            tr(
              "Quando Y é binária (0/1), o Modelo de Probabilidade Linear tem Var(Y | X) = p(X)[1 − p(X)], heterocedástica por construção; MQO segue não viesado, mas os erros-padrão usuais não valem e pedem a versão robusta ou WLS (Wooldridge, seções 7.5 e 8.5).",
              "When Y is binary (0/1), the Linear Probability Model has Var(Y | X) = p(X)[1 − p(X)], heteroskedastic by construction; OLS stays unbiased, but the usual standard errors are invalid and call for the robust version or WLS (Wooldridge, secs. 7.5 and 8.5)."
            ),
            tr(
              "Valores-p reportados após backward/stepwise não têm a distribuição de um teste escolhido antes de olhar os dados; para inferência confiável, use uma amostra nova (Agresti e Finlay, seção 14.1).",
              "P-values reported after backward/stepwise selection do not have the distribution of a test chosen before seeing the data; for reliable inference, use a fresh sample (Agresti & Finlay, sec. 14.1)."
            )
          ),
          c("LPM", tr("Pós-seleção", "Post-selection"))
        )
      )
    )
  )
}

rotulos_modelos_dag <- function(sigla) {
  c(
    tr("Sem controle (Y ~ D)", "No control (Y ~ D)"),
    sprintf(tr("Com controle (Y ~ D + %s)", "With control (Y ~ D + %s)"), sigla)
  )
}

mod_alem_multipla_server <- function(id, modo) {
  shiny::moduleServer(id, function(input, output, session) {
    params_deb <- shiny::reactive({
      list(
        diff_int = input$diff_int,
        diff_inc = input$diff_inc,
        hetero = input$hetero,
        tipo_dag = input$tipo_dag,
        lambda = input$lambda
      )
    }) |> shiny::debounce(200)

    res_chow <- shiny::reactive({
      p <- params_deb()
      shiny::req(p$diff_int, p$diff_inc)
      simular_chow_dummies(n_g = 60L, diff_int = p$diff_int, diff_inc = p$diff_inc)
    })

    res_hc <- shiny::reactive({
      p <- params_deb()
      shiny::req(p$hetero)
      simular_hc_multipla(n = 120L, hetero = p$hetero)
    })

    res_dag <- shiny::reactive({
      p <- params_deb()
      shiny::req(p$tipo_dag)
      simular_mau_controle(n = 250L, tipo = p$tipo_dag)
    })

    res_ridge <- shiny::reactive({
      p <- params_deb()
      shiny::req(p$lambda)
      simular_selecao_ridge(n = 50L, p = 8L, lambda = p$lambda)
    })

    output$titulo_alem <- shiny::renderText({
      switch(input$topico,
        chow = tr("Regressão por grupos e teste de Chow", "Group regressions and Chow test"),
        hc = tr("Resíduos sob heterocedasticidade e erros-padrão HC₀–HC₃", "Residuals under heteroskedasticity and HC₀–HC₃ standard errors"),
        dag = tr("Efeito estimado de D: sem controle vs. com controle (verdadeiro = 1,0)", "Estimated effect of D: without vs. with control (truth = 1.0)"),
        ridge = tr("Coeficientes verdadeiros vs. MQO, Backward e Ridge", "True coefficients vs. OLS, Backward, and Ridge")
      )
    })

    output$grafico_alem <- shiny::renderPlot(bg = "transparent", {
      m <- modo()
      pal <- paleta_modo(m)
      top <- input$topico

      if (identical(top, "chow")) {
        rc <- res_chow()
        df <- rc$df
        df$grupo <- ifelse(df$d == 1, tr("Grupo D = 1", "Group D = 1"), tr("Grupo D = 0", "Group D = 0"))
        ggplot2::ggplot(df, ggplot2::aes(x = x, y = y, colour = grupo)) +
          ggplot2::geom_point(alpha = 0.72, size = 2.0) +
          ggplot2::geom_smooth(method = "lm", formula = y ~ x, se = FALSE, linewidth = 1.1) +
          ggplot2::scale_colour_manual(values = c(pal$destaque, pal$referencia)) +
          ggplot2::labs(
            title = tr("Diferença estrutural entre dois grupos", "Structural difference between two groups"),
            subtitle = sprintf_p(tr("F de Chow(2, %d) = %s  (valor-p = %s)", "Chow F(2, %d) = %s  (p-value = %s)"), rc$df2, fmt_num(rc$f_chow, 2), fmt_p_app(rc$p_chow)),
            x = "X", y = "Y",
            caption = com_cores(tr("Retas separadas equivalem a Y ~ X + D + X·D ({destaque} vs. {referencia})", "Separate lines equal Y ~ X + D + X·D ({destaque} vs. {referencia})"), m)
          ) +
          tema_grafico(m) +
          ggplot2::theme(legend.position = "bottom", legend.title = ggplot2::element_blank())
      } else if (identical(top, "hc")) {
        rh <- res_hc()
        df <- rh$df
        df$res <- stats::residuals(stats::lm(y ~ x1 + x2, data = df))
        ggplot2::ggplot(df, ggplot2::aes(x = x1, y = res)) +
          ggplot2::geom_hline(yintercept = 0, linetype = "dashed", colour = pal$referencia) +
          ggplot2::geom_point(colour = pal$destaque, alpha = 0.72, size = 2.0) +
          ggplot2::labs(
            title = tr(
              quote(bold("Dispersão dos resíduos em função de " * X[1])),
              quote(bold("Residuals plotted against " * X[1]))
            ),
            subtitle = tr(
              quote("Amplitude em leque invalida o EP clássico, mas " * HC[0] * "–" * HC[3] * " permanecem consistentes"),
              quote("Fan-shaped spread invalidates classical SEs while " * HC[0] * "–" * HC[3] * " remain consistent")
            ),
            x = quote(X[1]), y = tr("Resíduo", "Residual"),
            caption = com_cores(tr("Pontos {destaque_f_pl}; linha {referencia_f} em zero", "{Destaque} points; {referencia} zero line"), m)
          ) +
          tema_grafico(m)
      } else if (identical(top, "dag")) {
        rd <- res_dag()
        rotulos_mod <- rotulos_modelos_dag(rd$sigla)
        df_bar <- data.frame(
          modelo = factor(rotulos_mod, levels = rotulos_mod),
          est = c(rd$sem_ctrl, rd$com_ctrl),
          ep = c(rd$ep_sem, rd$ep_com),
          stringsAsFactors = FALSE
        )
        ggplot2::ggplot(df_bar, ggplot2::aes(x = modelo, y = est, fill = modelo)) +
          ggplot2::geom_col(width = 0.5, alpha = 0.85) +
          ggplot2::geom_errorbar(ggplot2::aes(ymin = est - 1.96 * ep, ymax = est + 1.96 * ep), width = 0.16, colour = pal$linha) +
          ggplot2::geom_hline(yintercept = rd$beta_verdadeiro, linetype = "dashed", colour = pal$referencia, linewidth = 1.0) +
          ggplot2::scale_fill_manual(values = c(pal$destaque, pal$apoio)) +
          ggplot2::labs(
            title = rd$nome_ctrl,
            subtitle = sprintf(tr("Verdadeiro β = 1,0  |  Sem controle = %s  |  Com controle = %s",
                                  "True β = 1.0  |  No control = %s  |  With control = %s"),
                               fmt_num(rd$sem_ctrl, 3), fmt_num(rd$com_ctrl, 3)),
            x = NULL, y = tr("Estimativa (±1,96 EP)", "Estimate (±1.96 SE)"),
            caption = com_cores(tr("Linha {referencia_f} tracejada marca o efeito causal verdadeiro (1,0)", "Dashed {referencia} line marks the true causal effect (1.0)"), m)
          ) +
          tema_grafico(m) +
          ggplot2::theme(legend.position = "none")
      } else {
        rr <- res_ridge()
        df_l <- rbind(
          data.frame(variavel = rr$variavel, metodo = tr("Verdadeiro", "True"), valor = rr$verdadeiro, stringsAsFactors = FALSE),
          data.frame(variavel = rr$variavel, metodo = tr("MQO", "OLS"), valor = rr$mqo, stringsAsFactors = FALSE),
          data.frame(variavel = rr$variavel, metodo = tr("Backward (α = 0,05)", "Backward (α = 0.05)"), valor = rr$backward, stringsAsFactors = FALSE),
          data.frame(variavel = rr$variavel, metodo = "Ridge", valor = rr$ridge, stringsAsFactors = FALSE)
        )
        df_l$metodo <- factor(df_l$metodo, levels = unique(df_l$metodo))
        ggplot2::ggplot(df_l, ggplot2::aes(x = variavel, y = valor, fill = metodo)) +
          ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.75), width = 0.7) +
          ggplot2::scale_fill_manual(values = cores_viridis(4L, m)) +
          ggplot2::scale_x_discrete(labels = \(v) parse(text = sub("^x(\\d+)$", "x[\\1]", v))) +
          ggplot2::labs(
            title = tr(
              quote(bold("Ridge vs. seleção Backward (" * x[3] * ".." * x[8] * " = ruído)")),
              quote(bold("Ridge vs. Backward selection (" * x[3] * ".." * x[8] * " = noise)"))
            ),
            subtitle = sprintf("λ = %s", fmt_num(params_deb()$lambda, 1)),
            x = tr("Regressor", "Regressor"), y = tr("Coeficiente", "Coefficient"),
            caption = tr(
              quote("Sinal verdadeiro: " * x[1] * " = 0,8 e " * x[2] * " = −0,6; " * x[3] * ".." * x[8] * " são ruído puro"),
              quote("True signal: " * x[1] * " = 0.8 and " * x[2] * " = −0.6; " * x[3] * ".." * x[8] * " are pure noise")
            )
          ) +
          tema_grafico(m) +
          ggplot2::theme(legend.position = "bottom", legend.title = ggplot2::element_blank())
      }
    }, alt = tr(
      "Gráfico comparativo do tópico avançado selecionado (Chow, erros robustos HC, DAG/controles ou Ridge).",
      "Comparative chart for the selected advanced topic (Chow, HC robust SEs, DAG/controls, or Ridge)."
    ))

    output$tabela_alem <- shiny::renderUI({
      top <- input$topico
      if (identical(top, "chow")) {
        rc <- res_chow()
        tab <- as.data.frame(summary(rc$mod_full)$coefficients)
        termos <- rownames(tab)
        termos[termos == "(Intercept)"] <- tr("(Intercepto)", "(Intercept)")
        df_out <- data.frame(
          Termo = termos,
          Est = fmt_num(tab$Estimate, 3),
          EP = fmt_num(tab$`Std. Error`, 3),
          p = fmt_p_app(tab$`Pr(>|t|)`),
          stringsAsFactors = FALSE
        )
        names(df_out) <- c(tr("Termo", "Term"), tr("Estimativa", "Estimate"), tr("EP", "SE"), tr("Valor-p", "p-value"))
        tabela_html(df_out, c("", "num", "num", "num"))
      } else if (identical(top, "hc")) {
        tb <- res_hc()$tabela
        tb$termo[tb$termo == "(Intercept)"] <- tr("(Intercepto)", "(Intercept)")
        df_out <- data.frame(
          Termo = tb$termo,
          Est = fmt_num(tb$estimativa, 3),
          MQO = fmt_num(tb$MQO, 3),
          HC0 = fmt_num(tb$HC0, 3),
          HC1 = fmt_num(tb$HC1, 3),
          HC2 = fmt_num(tb$HC2, 3),
          HC3 = fmt_num(tb$HC3, 3),
          stringsAsFactors = FALSE
        )
        names(df_out)[1:3] <- c(tr("Termo", "Term"), tr("Estimativa", "Estimate"), tr("MQO", "OLS"))
        tabela_html(df_out, c("", rep("num", 6)))
      } else if (identical(top, "dag")) {
        rd <- res_dag()
        df_out <- data.frame(
          Modelo = rotulos_modelos_dag(rd$sigla),
          Est = fmt_num(c(rd$sem_ctrl, rd$com_ctrl), 4),
          EP = fmt_num(c(rd$ep_sem, rd$ep_com), 4),
          Vies = fmt_num(c(rd$sem_ctrl - rd$beta_verdadeiro, rd$com_ctrl - rd$beta_verdadeiro), 4),
          stringsAsFactors = FALSE
        )
        names(df_out) <- c(tr("Especificação", "Specification"), tr("Estimativa", "Estimate"), tr("EP", "SE"), tr("Viés (β̂ − 1)", "Bias (β̂ − 1)"))
        tabela_html(df_out, c("", "num", "num", "num"))
      } else {
        rr <- res_ridge()
        df_out <- data.frame(
          Var = rr$variavel,
          Verd = fmt_num(rr$verdadeiro, 2),
          MQO = fmt_num(rr$mqo, 3),
          Back = fmt_num(rr$backward, 3),
          P_back = ifelse(is.na(rr$p_backward), tr("removida", "dropped"), fmt_p_app(rr$p_backward)),
          Ridge = fmt_num(rr$ridge, 3),
          stringsAsFactors = FALSE
        )
        names(df_out) <- c(
          tr("Variável", "Variable"), tr("Verdadeiro", "True"), tr("MQO", "OLS"), "Backward",
          tr("Valor-p após seleção", "Post-selection p-value"), "Ridge"
        )
        tabela_html(df_out, c("", "num", "num", "num", "num", "num"))
      }
    })
  })
}
