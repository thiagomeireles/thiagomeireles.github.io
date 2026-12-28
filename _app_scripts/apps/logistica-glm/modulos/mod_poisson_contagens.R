# =============================================================================
# Script:  mod_poisson_contagens.R (Aba 3: Poisson, offset e superdispersão)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-28
#
# Entrada:
#   - _app_scripts/apps/logistica-glm/modulos/dados.R
# Saída:
#   - UI e server da regressão de Poisson (Kline, mosteiros com offset e
#     simulação de Poisson pura, Binomial Negativa e ZIP)
# =============================================================================

mod_poisson_contagens_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 315,
      shiny::selectInput(
        ns("fonte"),
        tr("Conjunto de dados", "Dataset"),
        choices = stats::setNames(
          c("simulacao", "kline", "mosteiros"),
          c(
            tr("Simulação de contagens", "Count simulation"),
            tr("Ferramentas na Oceania (Kline)", "Oceanic tools (Kline)"),
            tr("Mosteiros: exposição τ (McElreath)", "Monasteries: exposure τ (McElreath)")
          )
        ),
        selected = "simulacao"
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == 'mosteiros'", ns("fonte")),
        shiny::checkboxInput(
          ns("usar_offset"),
          tr("Incluir offset(log τ) de exposição", "Include exposure offset(log τ)"),
          value = TRUE
        )
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == 'simulacao'", ns("fonte")),
        shiny::radioButtons(
          ns("regime"),
          tr("Processo gerador", "Data-generating process"),
          choices = stats::setNames(
            c("poisson", "nb", "zip"),
            c(
              tr("Poisson pura (Var = μ)", "Pure Poisson (Var = μ)"),
              tr("Gama-Poisson / Bin. Negativa", "Gamma-Poisson / Neg. Binomial"),
              tr("Poisson inflacionada de zeros (ZIP)", "Zero-inflated Poisson (ZIP)")
            )
          ),
          selected = "nb"
        ),
        shiny::sliderInput(ns("n_p"), tr("Tamanho da amostra (n)", "Sample size (n)"),
                           min = 80L, max = 500L, value = 250L, step = 20L),
        shiny::sliderInput(ns("beta1_p"), tr("Efeito no log-taxa (β₁)", "Effect on log-rate (β₁)"),
                           min = -1.0, max = 1.5, value = 0.7, step = 0.1),
        shiny::conditionalPanel(
          condition = sprintf("input['%s'] == 'nb'", ns("regime")),
          shiny::sliderInput(ns("phi"), tr("Dispersão Gama-Poisson (φ; menor = mais variância)", "Gamma-Poisson dispersion (φ; lower = higher variance)"),
                             min = 0.4, max = 10.0, value = 1.2, step = 0.2)
        ),
        shiny::conditionalPanel(
          condition = sprintf("input['%s'] == 'zip'", ns("regime")),
          shiny::sliderInput(ns("pi_zero"), tr("Prob. de zero estrutural (π)", "Structural zero probability (π)"),
                             min = 0.05, max = 0.65, value = 0.35, step = 0.05)
        ),
        shiny::actionButton(ns("sortear_p"), tr("Nova amostra", "New sample"), class = "btn-outline-primary w-100")
      )
    ),
    bslib::layout_columns(
      col_widths = c(3, 3, 3, 3),
      bslib::value_box(
        title = tr("Fator de dispersão (σ̂)", "Dispersion factor (σ̂)"),
        value = shiny::textOutput(ns("vb_sigma")),
        theme = "primary"
      ),
      bslib::value_box(
        title = tr("Var(Y) / Média(Y) marginal", "Marginal Var(Y) / Mean(Y)"),
        value = shiny::textOutput(ns("vb_vm")),
        theme = "info"
      ),
      bslib::value_box(
        title = tr("Zeros obs. / esp. Poisson", "Obs. zeros / Poisson exp."),
        value = shiny::textOutput(ns("vb_zeros")),
        theme = "primary"
      ),
      bslib::value_box(
        title = shiny::textOutput(ns("vb4_p_tit")),
        value = shiny::textOutput(ns("vb4_p_val")),
        theme = "info"
      )
    ),
    bslib::card(
      bslib::card_header(shiny::textOutput(ns("tit_graf_p"))),
      bslib::card_body(
        shiny::plotOutput(ns("grafico_p"), height = "380px"),
        shiny::p(class = "text-muted small mb-0", shiny::textOutput(ns("nota_p")))
      )
    ),
    bslib::card(
      bslib::card_header(tr("Comparação de estimativas: Poisson MLE, QMLE, Binomial Negativa e ZIP", "Estimate comparison: Poisson MLE, QMLE, Negative Binomial and ZIP")),
      bslib::card_body(shiny::uiOutput(ns("tabela_p")))
    ),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(
          shiny::p(tr(
            "Na regressão de Poisson com ligação canônica log(μ) = β₀ + β₁X, Wooldridge (2013, seção 17.3) mostra que cada unidade adicional de X multiplica a contagem esperada por e^β₁, correspondendo a uma variação percentual exata de 100[e^β₁ − 1]%. Quando as observações acumulam eventos em janelas ou exposições distintas τᵢ, Gelman et al. (2013, seção 16.2) e McElreath (2020, seção 11.2.3) incluem log(τᵢ) como offset de inclinação fixa igual a 1 para comparar taxas na mesma base.",
            "In Poisson regression with canonical link log(μ) = β₀ + β₁X, Wooldridge (2013, sec. 17.3) shows that a unit increase in X multiplies the expected count by e^β₁, yielding an exact percent change of 100[e^β₁ − 1]%. When observations accumulate events over differing exposure windows τᵢ, Gelman et al. (2013, sec. 16.2) and McElreath (2020, sec. 11.2.3) include log(τᵢ) as an offset with fixed slope 1 so rates remain comparable."
          )),
          shiny::p(tr(
            "Ainda que a hipótese de equidispersão Var(Y | X) = E(Y | X) falhe, Wooldridge (2013, seção 17.3, eq. 17.35) demonstra que o estimador de Poisson permanece consistente para a média condicional por quase-máxima verossimilhança (QMLE). No entanto, sob superdispersão (σ̂² = Σ ûᵢ² / [ŷᵢ(n − k − 1)] > 1), os erros-padrão MLE subestimam a incerteza e precisam ser multiplicados por σ̂.",
            "Even when equidispersion Var(Y | X) = E(Y | X) fails, Wooldridge (2013, sec. 17.3, eq. 17.35) shows that the Poisson estimator remains consistent for the conditional mean via quasi-maximum likelihood (QMLE). Under overdispersion (σ̂² = Σ ûᵢ² / [ŷᵢ(n − k − 1)] > 1), however, standard MLE standard errors understate uncertainty and must be scaled by σ̂."
          )),
          shiny::p(tr(
            "Quando o objetivo é modelar a distribuição completa de contagens, McElreath (2020, seções 12.1.2 e 12.2) distingue dois mecanismos: a Binomial Negativa (mistura Gama-Poisson) acomoda heterogeneidade latente de taxas com Var(Y) = λ + λ²/φ, ao passo que o modelo inflacionado de zeros (ZIP) combina uma probabilidade π de zero estrutural com um processo de contagem Poisson(λ).",
            "When modeling the full count distribution matters, McElreath (2020, secs. 12.1.2 and 12.2) separates two mechanisms: the Negative Binomial (Gamma-Poisson mixture) accommodates latent rate heterogeneity with Var(Y) = λ + λ²/φ, whereas the zero-inflated Poisson (ZIP) mixes a structural-zero probability π with a Poisson(λ) count process."
          )),
          shiny::p(shiny::strong(tr("Experimente: ", "Try it: ")), tr(
            "troque para \"Mosteiros\" e desmarque o offset(log τ) para ver a estimativa do mosteiro novo saltar 7× (misturando contagens semanais com diárias); em \"Kline\", compare a curva de baixo contato com e sem o Havaí; depois volte à simulação em ZIP e contraste os zeros observados com os previstos pela Poisson.",
            "switch to \"Monasteries\" and uncheck offset(log τ) to see the new monastery's estimate jump 7× (mixing weekly and daily counts); in \"Kline\", compare the low-contact curve with and without Hawaii; then return to the ZIP simulation and contrast observed zeros against Poisson predictions."
          ))
        )
      ),
      cartao_cuidados(
        tr("Cuidados", "Watch out"),
        stats::setNames(
          list(
            tr(
              "McElreath (2020, seção 10.2) alerta contra a \"histomancia\": não descarte a Poisson apenas porque Var(Y)/Média(Y) marginal excede 1, uma vez que misturar grupos com taxas distintas sempre infla a variância bruta antes de condicionar em X. Avalie a superdispersão nos resíduos via σ̂.",
              "McElreath (2020, sec. 10.2) warns against \"histomancy\": do not discard Poisson merely because marginal Var(Y)/Mean(Y) exceeds 1, since mixing groups with different rates always inflates crude variance before conditioning on X. Diagnose overdispersion from residual σ̂."
            ),
            tr(
              "McElreath (2020, seções 10.2.5 e 12.1.3) mostra que critérios como AIC, deviance e WAIC não podem comparar famílias de verossimilhança distintas (ex.: Normal vs. Poisson) nem modelos Gama-Poisson em níveis diferentes de agregação, dado que as constantes normalizadoras e os parâmetros latentes por linha não se cancelam.",
              "McElreath (2020, secs. 10.2.5 and 12.1.3) shows that AIC, deviance and WAIC cannot compare distinct likelihood families (e.g., Normal vs. Poisson) or Gamma-Poisson models across aggregation levels, given that normalizing constants and row-level latent parameters do not cancel."
            )
          ),
          c(
            tr("Evite histomancia", "Avoid histomancy"),
            tr("Critérios de informação", "Information criteria")
          )
        )
      )
    )
  )
}

mod_poisson_contagens_server <- function(id, modo) {
  shiny::moduleServer(id, function(input, output, session) {
    semente_rv <- shiny::reactiveVal(2026L)

    shiny::observeEvent(input$sortear_p, {
      semente_rv(semente_rv() + 1L)
    })

    base_p <- shiny::reactive({
      gerar_base_contagens(n_max = 500L, semente = semente_rv())
    })

    params_p <- shiny::reactive({
      list(
        fonte = input$fonte,
        regime = input$regime,
        usar_offset = isTRUE(input$usar_offset),
        n = input$n_p,
        beta1 = input$beta1_p,
        phi = input$phi,
        pi_zero = input$pi_zero
      )
    }) |> shiny::debounce(200)

    ajuste_p <- shiny::reactive({
      p <- params_p()
      shiny::req(p$fonte)
      ajustar_aba3_poisson(
        fonte = p$fonte,
        regime = if (is.null(p$regime)) "nb" else p$regime,
        usar_offset = p$usar_offset,
        n = if (is.finite(p$n)) p$n else 250L,
        beta1 = if (is.finite(p$beta1)) p$beta1 else 0.7,
        phi = if (is.finite(p$phi)) p$phi else 1.2,
        pi_zero = if (is.finite(p$pi_zero)) p$pi_zero else 0.35,
        base_sim = base_p()
      )
    })

    output$vb_sigma <- shiny::renderText(fmt_num(ajuste_p()$sigma_hat, 3))
    output$vb_vm <- shiny::renderText(fmt_num(ajuste_p()$razao_var_media, 2))
    output$vb_zeros <- shiny::renderText({
      r <- ajuste_p()
      paste0(r$zeros_obs, " / ", fmt_num(r$zeros_esp_pois, 1))
    })

    output$vb4_p_tit <- shiny::renderText({
      r <- ajuste_p()
      if (identical(r$fonte, "mosteiros")) return(tr("Taxa novo (verd. = 0,5/dia)", "New rate (true = 0.5/day)"))
      if (identical(r$fonte, "kline")) return(tr("β̂₁ baixo (com / sem Havaí)", "Low-contact β̂₁ (w/ & w/o Hawaii)"))
      tr("φ̂ NB / π̂ zero (ZIP)", "NB φ̂ / ZIP π̂ zero")
    })

    output$vb4_p_val <- shiny::renderText({
      r <- ajuste_p()
      if (identical(r$fonte, "mosteiros")) return(fmt_num(r$taxa_novo, 2))
      if (identical(r$fonte, "kline")) {
        b_com <- stats::coef(r$mod_p)[["x"]]
        b_sem <- stats::coef(r$mod_p_no_hawaii)[["x"]]
        return(paste0(fmt_num(b_com, 2), " / ", fmt_num(b_sem, 2)))
      }
      paste0(fmt_num(r$nb_fit$phi, 2), " / ", fmt_pct(r$zip_fit$p_zero, 0))
    })

    output$tit_graf_p <- shiny::renderText({
      r <- ajuste_p()
      if (identical(r$fonte, "kline")) {
        return(tr("Kline (Oceania): ferramentas vs. log(população) e influência do Havaí",
                  "Kline (Oceania): tools vs. log(population) and Hawaii's leverage"))
      }
      if (identical(r$fonte, "mosteiros")) {
        return(tr("Mosteiros: impacto do offset(log τ) na taxa estimada por dia",
                  "Monasteries: effect of offset(log τ) on the estimated daily rate"))
      }
      tr("Contagens observadas vs. esperadas (Poisson, Binomial Negativa e ZIP)",
         "Observed vs. expected counts (Poisson, Negative Binomial and ZIP)")
    })

    output$grafico_p <- shiny::renderPlot({
      r <- ajuste_p()
      m <- modo()
      pal <- paleta_modo(m)

      if (identical(r$fonte, "kline")) {
        d <- r$df
        gx_hi <- seq(min(d$x) - 0.15, max(d$x[d$contato_alto == 1L]) + 0.45, length.out = 80L)
        gx_lo <- seq(min(d$x) - 0.15, max(d$x) + 0.15, length.out = 100L)
        b_full <- stats::coef(r$mod_p)
        b_nh <- stats::coef(r$mod_p_no_hawaii)
        niveis_kl <- c(
          tr("Alto contato", "High contact"),
          tr("Baixo contato (com Havaí)", "Low contact (with Hawaii)"),
          tr("Baixo contato (sem Havaí)", "Low contact (no Hawaii)")
        )
        curvas <- rbind(
          data.frame(x = gx_hi, y = exp(b_full[[1]] + (b_full[[2]] + b_full[[4]]) * gx_hi + b_full[[3]]),
                     modelo = niveis_kl[1]),
          data.frame(x = gx_lo, y = exp(b_full[[1]] + b_full[[2]] * gx_lo),
                     modelo = niveis_kl[2]),
          data.frame(x = gx_lo, y = exp(b_nh[[1]] + b_nh[[2]] * gx_lo),
                     modelo = niveis_kl[3])
        )
        curvas$modelo <- factor(curvas$modelo, levels = niveis_kl)
        cores <- stats::setNames(c(pal$destaque, pal$referencia, pal$apoio), niveis_kl)
        # Deslocamentos verticais dedicados por ilha para evitar qualquer colisão com linhas ou vizinhos
        d$y_rot <- d$y + c(-4.2, 4.0, -4.2, 4.2, -4.2, -4.2, 4.2, -4.2, 4.2, 4.5)
        return(
          ggplot2::ggplot() +
            ggplot2::geom_line(data = curvas, ggplot2::aes(x = x, y = y, colour = modelo, linetype = modelo), linewidth = 1.1) +
            ggplot2::geom_point(data = d, ggplot2::aes(x = x, y = y, shape = contato), colour = pal$texto, size = 3.5, stroke = 1.0) +
            ggplot2::geom_text(data = d, ggplot2::aes(x = x, y = y_rot, label = cultura),
                               size = 3.4, colour = pal$secundario) +
            ggplot2::scale_colour_manual(values = cores) +
            ggplot2::scale_linetype_manual(values = stats::setNames(c("solid", "dashed", "dotted"), niveis_kl)) +
            ggplot2::scale_shape_manual(values = c(low = 1, high = 16), guide = "none") +
            ggplot2::scale_x_continuous(labels = rotulos_eixo(), expand = ggplot2::expansion(mult = c(0.06, 0.08))) +
            ggplot2::scale_y_continuous(labels = rotulos_eixo(), expand = ggplot2::expansion(mult = c(0.08, 0.12))) +
            ggplot2::labs(
              title = tr("Complexidade tecnológica e curva Poisson exponencial", "Technological complexity and exponential Poisson curve"),
              subtitle = tr("Sem o Havaí, a inclinação de baixo contato cai de 0,40 para 0,33 e seu EP triplica",
                            "Without Hawaii, the low-contact slope drops from 0.40 to 0.33 and its SE triples"),
              x = tr("log(população) padronizado", "Standardized log(population)"),
              y = tr("Total de ferramentas", "Total tools"),
              colour = NULL, linetype = NULL,
              caption = tr("Círculo cheio: alto contato; aberto: baixo | Kline e Boyd (2010); McElreath (2020, seção 11.2.1)",
                           "Filled circle: high contact; open: low | Kline & Boyd (2010); McElreath (2020, sec. 11.2.1)")
            ) +
            tema_grafico(m) +
            ggplot2::theme(legend.position = "bottom")
        )
      }

      if (identical(r$fonte, "mosteiros")) {
        df_bar <- data.frame(
          grupo = factor(
            c(tr("Antigo (verd. = 1,5/dia)", "Old (true = 1.5/day)"),
              tr("Novo (verd. = 0,5/dia)", "New (true = 0.5/day)")),
            levels = c(tr("Antigo (verd. = 1,5/dia)", "Old (true = 1.5/day)"),
                       tr("Novo (verd. = 0,5/dia)", "New (true = 0.5/day)"))
          ),
          estimado = c(r$taxa_antigo, r$taxa_novo),
          verdadeiro = c(1.5, 0.5)
        )
        return(
          ggplot2::ggplot(df_bar, ggplot2::aes(x = grupo)) +
            ggplot2::geom_col(ggplot2::aes(y = estimado, fill = tr("Estimado", "Estimated")),
                              width = 0.48, alpha = 0.9) +
            ggplot2::geom_point(ggplot2::aes(y = verdadeiro, colour = tr("Verdadeiro", "True")),
                                size = 4.5, shape = 18) +
            ggplot2::scale_fill_manual(values = stats::setNames(pal$destaque, tr("Estimado", "Estimated"))) +
            ggplot2::scale_colour_manual(values = stats::setNames(pal$referencia, tr("Verdadeiro", "True"))) +
            ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
            ggplot2::labs(
              title = if (isTRUE(r$usar_offset)) {
                tr("Com offset(log τ): taxas comparáveis por dia", "With offset(log τ): comparable daily rates")
              } else {
                tr("Sem offset(log τ): mistura de 1 dia e 7 dias", "Without offset(log τ): 1-day and 7-day counts mixed")
              },
              subtitle = if (isTRUE(r$usar_offset)) {
                tr("A exposição τ = 7 entra como log(7) fixo com inclinação 1",
                   "Exposure τ = 7 enters as fixed log(7) with slope 1")
              } else {
                tr("Sem compensar τ = 7, a taxa estimada do mosteiro novo salta 7× (5,50/semana lidos como diários)",
                   "Without offsetting τ = 7, the new monastery's estimate jumps 7× (5.50/week read as daily)")
              },
              x = NULL,
              y = tr("Manuscritos por unidade", "Manuscripts per unit"),
              fill = NULL, colour = NULL,
              caption = tr("Inspirado em McElreath (2020, seção 11.2.3)", "Inspired by McElreath (2020, sec. 11.2.3)")
            ) +
            tema_grafico(m) +
            ggplot2::theme(legend.position = "bottom")
        )
      }

      # Simulação: barras observadas + linhas esperadas Poisson, NB e ZIP
      df_d <- r$dist_df
      niveis_m <- c("Poisson", tr("Bin. Negativa", "Neg. Binomial"), "ZIP")
      linhas <- rbind(
        data.frame(k = df_d$k, esp = df_d$poisson, modelo = niveis_m[1]),
        data.frame(k = df_d$k, esp = df_d$nb, modelo = niveis_m[2]),
        data.frame(k = df_d$k, esp = df_d$zip, modelo = niveis_m[3])
      )
      linhas$modelo <- factor(linhas$modelo, levels = niveis_m)
      cores_l <- stats::setNames(c(pal$apoio, pal$referencia, pal$destaque), niveis_m)
      ggplot2::ggplot() +
        ggplot2::geom_col(data = df_d, ggplot2::aes(x = k, y = obs),
                          fill = pal$neutro, alpha = 0.65, width = 0.72) +
        ggplot2::geom_line(data = linhas, ggplot2::aes(x = k, y = esp, colour = modelo, linetype = modelo),
                           linewidth = 1.05) +
        ggplot2::geom_point(data = linhas, ggplot2::aes(x = k, y = esp, colour = modelo), size = 2.0) +
        ggplot2::scale_colour_manual(values = cores_l) +
        ggplot2::scale_linetype_manual(values = stats::setNames(c("dashed", "solid", "dotdash"), niveis_m)) +
        ggplot2::scale_x_continuous(breaks = df_d$k, labels = df_d$rotulo_k) +
        ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
        ggplot2::labs(
          title = tr("Frequências observadas vs. ajustadas por modelo", "Observed vs. model-predicted count frequencies"),
          subtitle = sprintf(
            tr("Barras: dados observados | Zeros: obs. %s, Poisson %s, NB %s, ZIP %s",
               "Bars: observed data | Zeros: obs. %s, Poisson %s, NB %s, ZIP %s"),
            r$zeros_obs, fmt_num(r$zeros_esp_pois, 1),
            fmt_num(r$zeros_esp_nb, 1), fmt_num(r$zeros_esp_zip, 1)
          ),
          x = tr("Contagem Y", "Count Y"),
          y = tr("Frequência", "Frequency"),
          colour = NULL, linetype = NULL,
          caption = tr("Paleta viridis | Estimativa NB e ZIP via stats::optim()", "Viridis palette | NB and ZIP estimated via stats::optim()")
        ) +
        tema_grafico(m) +
        ggplot2::theme(legend.position = "bottom")
    }, alt = function() {
      r <- ajuste_p()
      if (identical(r$fonte, "kline")) {
        tr("Dispersão do conjunto Kline com curvas Poisson ajustadas com e sem o Havaí.",
           "Kline dataset scatterplot with Poisson curves fitted with and without Hawaii.")
      } else if (identical(r$fonte, "mosteiros")) {
        tr("Gráfico de barras comparando taxas estimadas dos mosteiros com ou sem offset de exposição.",
           "Bar chart comparing estimated monastery rates with or without exposure offset.")
      } else {
        tr("Histograma de contagens observadas com curvas esperadas de Poisson, Binomial Negativa e ZIP.",
           "Observed count histogram with expected curves for Poisson, Negative Binomial and ZIP.")
      }
    })

    output$nota_p <- shiny::renderText({
      r <- ajuste_p()
      if (identical(r$fonte, "mosteiros")) {
        return(sprintf(
          tr("Razão de taxa (novo / antigo) = %s (verdadeira = 0,5 / 1,5 = 0,33).",
             "Rate ratio (new / old) = %s (true = 0.5 / 1.5 = 0.33)."),
          fmt_num(r$irr_novo, 3)
        ))
      }
      if (identical(r$fonte, "kline")) {
        return(sprintf(
          tr("Superdispersão nos resíduos: σ̂² = %s (σ̂ = %s). Os erros-padrão QMLE multiplicam os MLE por %s (Wooldridge, eq. 17.35).",
             "Residual overdispersion: σ̂² = %s (σ̂ = %s). QMLE standard errors scale MLE SEs by %s (Wooldridge, eq. 17.35)."),
          fmt_num(r$sigma2_hat, 2), fmt_num(r$sigma_hat, 2), fmt_num(r$sigma_hat, 2)
        ))
      }
      sprintf(
        tr("Superdispersão σ̂² = %s (σ̂ = %s): os β̂ de Poisson e QMLE são idênticos, mas os EPs de QMLE são %s× maiores.",
           "Overdispersion σ̂² = %s (σ̂ = %s): Poisson and QMLE β̂ are identical, while QMLE SEs are %s× larger."),
        fmt_num(r$sigma2_hat, 2), fmt_num(r$sigma_hat, 2), fmt_num(r$sigma_hat, 2)
      )
    })

    output$tabela_p <- shiny::renderUI({
      r <- ajuste_p()
      if (identical(r$fonte, "kline")) {
        cf <- r$coefs_df
        pct_vec <- ifelse(cf$termo == "(Intercept)", "—", paste0(fmt_num(cf$pct_exato, 1), "%"))
        mapa_kline <- c(
          "(Intercept)" = tr("Intercepto (baixo contato)", "Intercept (low contact)"),
          "x" = tr("log(pop) pad. (baixo contato)", "Std. log(pop) (low contact)"),
          "contato_alto" = tr("Contato alto (em x = 0)", "High contact (at x = 0)"),
          "x:contato_alto" = tr("log(pop) pad. × contato alto", "Std. log(pop) × high contact")
        )
        rot_termo <- unname(mapa_kline[cf$termo])
        df_t <- data.frame(
          termo = rot_termo,
          est = fmt_num(cf$est, 3),
          ep_mle = fmt_num(cf$ep_mle, 3),
          ep_qmle = fmt_num(cf$ep_qmle, 3),
          irr = fmt_num(cf$irr, 3),
          pct = pct_vec,
          stringsAsFactors = FALSE
        )
        names(df_t) <- c(tr("Termo", "Term"), "β̂", tr("EP MLE", "MLE SE"),
                         tr("EP QMLE (×σ̂)", "QMLE SE (×σ̂)"), "e^β̂", tr("Var. % exata", "Exact % chg."))
        return(tabela_html(df_t, c("", "num", "num", "num", "num", "num")))
      }

      if (identical(r$fonte, "mosteiros")) {
        rot_m <- ifelse(names(r$b) == "(Intercept)", tr("Intercepto (antigo)", "Intercept (old)"),
                        tr("Novo (1 vs. antigo)", "New (1 vs. old)"))
        df_t <- data.frame(
          termo = rot_m,
          est = fmt_num(unname(r$b), 3),
          ep = fmt_num(unname(r$se), 3),
          irr = fmt_num(exp(unname(r$b)), 3),
          stringsAsFactors = FALSE
        )
        names(df_t) <- c(tr("Termo", "Term"), "β̂", tr("EP", "SE"), "e^β̂")
        return(tabela_html(df_t, c("", "num", "num", "num")))
      }

      df_t <- data.frame(
        modelo = c(
          "Poisson MLE",
          tr("Quasi-Poisson (QMLE)", "Quasi-Poisson (QMLE)"),
          tr("Binomial Negativa", "Negative Binomial"),
          "ZIP"
        ),
        b1 = c(
          fmt_num(r$tab_p["x", "Estimate"], 3),
          fmt_num(r$tab_p["x", "Estimate"], 3),
          fmt_num(r$nb_fit$b1, 3),
          fmt_num(r$zip_fit$b1, 3)
        ),
        ep = c(
          fmt_num(r$tab_p["x", "Std. Error"], 3),
          fmt_num(r$tab_p["x", "Std. Error"] * r$sigma_hat, 3),
          fmt_num(r$nb_fit$se_b1, 3),
          fmt_num(r$zip_fit$se_b1, 3)
        ),
        irr = c(
          fmt_num(exp(r$tab_p["x", "Estimate"]), 3),
          fmt_num(exp(r$tab_p["x", "Estimate"]), 3),
          fmt_num(exp(r$nb_fit$b1), 3),
          fmt_num(exp(r$zip_fit$b1), 3)
        ),
        zeros = c(
          fmt_num(r$zeros_esp_pois, 1),
          fmt_num(r$zeros_esp_pois, 1),
          fmt_num(r$zeros_esp_nb, 1),
          fmt_num(r$zeros_esp_zip, 1)
        ),
        stringsAsFactors = FALSE
      )
      names(df_t) <- c(tr("Modelo", "Model"), "β̂₁", tr("EP(β̂₁)", "SE(β̂₁)"), "e^β̂₁", tr("Zeros esp.", "Exp. zeros"))
      tabela_html(df_t, c("", "num", "num", "num", "num"))
    })
  })
}
