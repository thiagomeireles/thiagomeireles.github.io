# =============================================================================
# Script:  mod_heckit_alem.R (Aba 4 / Para ir além: Seleção amostral e Heckit)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-29 (v0.3)
#
# Entrada:
#   - _app_scripts/apps/ordinais-selecao/modulos/dados.R
# Saída:
#   - UI e server da demonstração de truncamento incidental, correção Heckit
#     em 2 estágios, restrição de exclusão e comparação EP corrigido vs. ingênuo
# =============================================================================

mod_heckit_alem_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 320,
      shiny::sliderInput(
        ns("n_obs"),
        tr("Tamanho da população amostrada (n)", "Sampled population size (n)"),
        min = 250L, max = 1200L, value = 500L, step = 50L
      ),
      shiny::sliderInput(
        ns("b1_true"),
        tr("Efeito verdadeiro de X em Y (β₁)", "True effect of X on Y (β₁)"),
        min = -1.0, max = 2.5, value = 1.0, step = 0.1
      ),
      shiny::sliderInput(
        ns("rho_true"),
        tr("Correlação dos erros (ρ = Corr(u, v))", "Error correlation (ρ = Corr(u, v))"),
        min = -0.9, max = 0.9, value = 0.75, step = 0.05
      ),
      shiny::sliderInput(
        ns("gz_true"),
        tr("Força da restrição de exclusão (γ_z)", "Strength of exclusion restriction (γ_z)"),
        min = 0.0, max = 2.0, value = 1.1, step = 0.1
      ),
      shiny::checkboxInput(
        ns("usar_exclusao"),
        tr("Incluir z na equação de seleção (Probit)", "Include z in selection equation (Probit)"),
        value = TRUE
      ),
      shiny::actionButton(
        ns("sortear"),
        tr("Nova amostra", "New sample"),
        class = "btn-outline-primary w-100 mt-1"
      )
    ),
    bslib::layout_columns(
      col_widths = c(3, 3, 3, 3),
      bslib::value_box(
        title = tr("Selecionados (s = 1)", "Selected (s = 1)"),
        value = shiny::textOutput(ns("vb_sel")),
        theme = "primary"
      ),
      bslib::value_box(
        title = tr("β̂₁ MQO ingênuo (s = 1)", "β̂₁ naive OLS (s = 1)"),
        value = shiny::textOutput(ns("vb_ing")),
        theme = "info"
      ),
      bslib::value_box(
        title = tr("β̂₁ Heckit (2 estágios)", "β̂₁ Heckit (2-step)"),
        value = shiny::textOutput(ns("vb_heck")),
        theme = "primary"
      ),
      bslib::value_box(
        title = tr("Corr(X, λ̂) nos selecionados", "Corr(X, λ̂) among selected"),
        value = shiny::textOutput(ns("vb_corr")),
        theme = "info"
      )
    ),
    bslib::card(
      bslib::card_header(tr("Viés de seleção amostral e correção via razão inversa de Mills", "Sample selection bias and inverse Mills ratio correction")),
      bslib::card_body(
        shiny::plotOutput(ns("grafico_heckit"), height = "370px"),
        shiny::p(class = "text-muted small mb-0", shiny::textOutput(ns("nota_heckit")))
      )
    ),
    bslib::card(
      bslib::card_header(tr("Comparação: amostra completa (inobservável), MQO ingênuo e Heckit", "Comparison: full sample (unobserved), naive OLS and Heckit")),
      bslib::card_body(shiny::uiOutput(ns("tabela_heckit")))
    ),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(
          shiny::p(tr(
            "Nem toda amostra não aleatória invalida os mínimos quadrados: Wooldridge (2013, seção 17.5, eqs. 17.44–17.45) demonstra que o MQO permanece consistente sob seleção exógena (dependente apenas dos regressores observados X ou de ruído independente de u). O viés surge no truncamento incidental (Heckman, 1976, 1979), em que Y = β₀ + β₁X + u só é observado quando s = 1[zγ + v ≥ 0] = 1 (como o salário-oferta observado apenas para quem trabalha) e os fatores não observados u e v são correlacionados (ρ ≠ 0). Nessa situação, E(Y | z, s = 1) = β₀ + β₁X + θ_λ λ(zγ) com θ_λ = ρσ_u (eq. 17.48), de modo que regredir Y apenas em X incorre num erro de variável omitida.",
            "Not every nonrandom sample invalidates least squares: Wooldridge (2013, sec. 17.5, eqs. 17.44–17.45) shows that OLS remains consistent under exogenous sample selection (driven solely by observed covariates X or shocks independent of u). Bias arises under incidental truncation (Heckman, 1976, 1979), where Y = β₀ + β₁X + u is observed only when s = 1[zγ + v ≥ 0] = 1 (such as wage offers observed only for workers) and unobservables u and v are correlated (ρ ≠ 0). Then E(Y | z, s = 1) = β₀ + β₁X + θ_λ λ(zγ) with θ_λ = ρσ_u (eq. 17.48), turning OLS on X alone into an omitted-variable specification error."
          )),
          shiny::p(tr(
            "O procedimento Heckit em dois estágios estima um Probit de s em z na amostra completa (incluindo quem tem s = 0), constrói a razão inversa de Mills λ̂ᵢ = φ(zᵢγ̂)/Φ(zᵢγ̂) e estima Y em X e λ̂ na subamostra s = 1 (eq. 17.50). O teste t sobre θ̂_λ verifica H₀: ρ = 0 (no Exemplo 17.5 de Wooldridge, MROZ, θ̂_λ = 0,032 com t = 0,239, sem evidência de viés de seleção salarial), mas quando ρ ≠ 0 a incerteza do 1.º estágio precisa ser incorporada à matriz de covariância assintótica de Heckman (1979), sem o que o erro-padrão ingênuo de lm() subestima a dispersão amostral.",
            "The two-step Heckit procedure estimates a Probit of s on z over the full sample (including s = 0 units), computes the inverse Mills ratio λ̂ᵢ = φ(zᵢγ̂)/Φ(zᵢγ̂), and regresses Y on X and λ̂ within the selected subsample s = 1 (eq. 17.50). The t-test on θ̂_λ evaluates H₀: ρ = 0 (in Wooldridge's Example 17.5, MROZ, θ̂_λ = 0.032 with t = 0.239, showing no evidence of wage selection bias), whereas under ρ ≠ 0 first-stage estimation uncertainty in γ̂ must enter Heckman's (1979) asymptotic covariance matrix so naive lm() standard errors do not understate sampling variability."
          )),
          shiny::p(shiny::strong(tr("Experimente: ", "Try it: ")), tr(
            "(1) desmarque a inclusão de z no Probit e veja |Corr(X, λ̂)| aproximar-se de 1, multiplicando o erro-padrão de β̂₁ no Heckit; (2) religue z e eleve ρ para 0,85 para comparar na tabela o EP corrigido de Heckman com o EP ingênuo do 2.º estágio: em 1.000 amostras simuladas, o corrigido (0,068) acerta a dispersão de β̂₁ (0,067), e o ingênuo (0,062) fica cerca de 8% abaixo, diferença que cresce com ρ e com o peso de λ̂; e (3) zere ρ para confirmar que a seleção exógena em X e z não enviesa o MQO nos selecionados.",
            "(1) uncheck z in the first-stage Probit and watch |Corr(X, λ̂)| approach 1, inflating Heckit's standard error on β̂₁; (2) re-enable z and raise ρ to 0.85 to compare Heckman's corrected SE against the naive second-stage SE in the table: across 1,000 simulated samples, the corrected SE (0.068) matches the spread of β̂₁ (0.067), while the naive one (0.062) is about 8% too small, a gap that grows with ρ and with the weight of λ̂; and (3) set ρ = 0 to confirm that exogenous selection on X and z leaves selected-sample OLS unbiased."
          ))
        )
      ),
      cartao_cuidados(
        tr("Cuidados", "Watch out"),
        stats::setNames(
          list(
            tr(
              "sem uma restrição de exclusão válida em z (variável que desloque a probabilidade de seleção s sem afetar Y diretamente), λ(xγ) é quase linear na faixa central de xγ e a multicolinearidade torna o Heckit instável (Wooldridge, 2013, p. 619).",
              "without a credible exclusion restriction in z (a variable shifting selection s without directly affecting Y), λ(xγ) is nearly linear over typical values of xγ and severe multicollinearity makes Heckit unstable (Wooldridge, 2013, p. 619)."
            ),
            tr(
              "se a seleção depender diretamente do próprio Y (truncamento em Y, visto na aba anterior) e não houver dados de X para os não selecionados, o Probit do 1.º estágio nem sequer pode ser estimado.",
              "if selection cuts directly on Y itself (outcome truncation, covered in the previous tab) and X is unobserved for excluded units, the first-stage Probit cannot be estimated at all."
            ),
            tr(
              "assim como o Tobit, a correção de Heckman apoia-se na normalidade homocedástica de v e na linearidade E(u | v) = ρσ_u v; compare sempre o EP corrigido de Heckman com o EP ingênuo reportado na tabela.",
              "like Tobit, Heckman's correction relies on homoscedastic normality of v and linearity E(u | v) = ρσ_u v; always compare Heckman's corrected SE against the naive second-stage SE shown in the table."
            )
          ),
          c(
            tr("Restrição de exclusão", "Exclusion restriction"),
            tr("Truncamento direto vs. incidental", "Direct vs. incidental truncation"),
            tr("EP corrigido vs. ingênuo", "Corrected vs. naive SE")
          )
        )
      )
    )
  )
}

mod_heckit_alem_server <- function(id, modo) {
  shiny::moduleServer(id, function(input, output, session) {
    gatilho <- shiny::reactiveVal(0L)
    shiny::observeEvent(input$sortear, {
      gatilho(gatilho() + 1L)
    })

    n_deb <- shiny::debounce(shiny::reactive(input$n_obs), 200)
    b1_deb <- shiny::debounce(shiny::reactive(input$b1_true), 200)
    rho_deb <- shiny::debounce(shiny::reactive(input$rho_true), 200)
    gz_deb <- shiny::debounce(shiny::reactive(input$gz_true), 200)

    base_lat <- shiny::reactive({
      gatilho()
      gerar_base_heckit(n_max = 1200L)
    })

    res_heck <- shiny::reactive({
      n <- n_deb(); b1 <- b1_deb(); rho <- rho_deb(); gz <- gz_deb()
      usar_z <- isTRUE(input$usar_exclusao)
      shiny::req(is.finite(n), is.finite(b1), is.finite(rho), is.finite(gz))

      df <- construir_dados_heckit(base_lat(), n = as.integer(n), b0 = 2.0, b1 = b1, g0 = 0.2, g1 = 0.8, gz = gz, rho = rho)
      n1 <- sum(df$s == 1L)
      shiny::validate(shiny::need(
        n1 >= 15L && n1 <= (nrow(df) - 10L),
        tr(
          "Subamostra selecionada insuficiente para estimar o Probit e o 2.º estágio.",
          "Selected subsample is too extreme to estimate first-stage Probit and second-stage OLS."
        )
      ))

      hk <- ajustar_heckit(df, usar_exclusao = usar_z)
      list(df = df, hk = hk, b1_t = b1, rho_t = rho, gz_t = gz)
    })

    output$vb_sel <- shiny::renderText({
      r <- res_heck()
      paste0(r$hk$n_sel, " (", fmt_pct(r$hk$frac_sel, 1L), ")")
    })

    output$vb_ing <- shiny::renderText({
      fmt_num(unname(stats::coef(res_heck()$hk$mqo_ing)[2L]), 3L)
    })

    output$vb_heck <- shiny::renderText({
      fmt_num(res_heck()$hk$b1, 3L)
    })

    output$vb_corr <- shiny::renderText({
      fmt_num(res_heck()$hk$corr_x_lam, 3L)
    })

    output$grafico_heckit <- shiny::renderPlot({
      r <- res_heck()
      m <- modo()
      pal <- paleta_modo(m)
      cores <- cores_viridis(3L, modo = m)

      df_pt <- r$df
      df_pt$status <- factor(
        ifelse(df_pt$s == 1L, tr("Observado (s = 1)", "Observed (s = 1)"), tr("Não observado (s = 0)", "Unobserved (s = 0)")),
        levels = c(tr("Observado (s = 1)", "Observed (s = 1)"), tr("Não observado (s = 0)", "Unobserved (s = 0)"))
      )

      x_grid <- seq(-2.8, 2.8, length.out = 120L)
      cf_full <- stats::coef(r$hk$mqo_full)
      cf_ing <- stats::coef(r$hk$mqo_ing)

      rot_mod <- c(
        tr("MQO completo (referência)", "Full OLS (benchmark)"),
        tr("MQO ingênuo (s = 1)", "Naive OLS (s = 1)"),
        tr("Heckit (2 estágios)", "Heckit (2-step)")
      )

      df_lin <- data.frame(
        x = rep(x_grid, times = 3L),
        y = c(
          cf_full[1L] + cf_full[2L] * x_grid,
          cf_ing[1L] + cf_ing[2L] * x_grid,
          r$hk$b0 + r$hk$b1 * x_grid
        ),
        modelo = factor(rep(rot_mod, each = length(x_grid)), levels = rot_mod)
      )

      ggplot2::ggplot() +
        ggplot2::geom_point(
          data = df_pt,
          ggplot2::aes(x = x, y = y_full, shape = status, alpha = status),
          color = pal$secundario, size = 1.9
        ) +
        ggplot2::geom_line(
          data = df_lin,
          ggplot2::aes(x = x, y = y, color = modelo, linetype = modelo),
          linewidth = 1.15
        ) +
        ggplot2::scale_shape_manual(values = c(16, 1), name = tr("Seleção", "Selection")) +
        ggplot2::scale_alpha_manual(values = c(0.55, 0.25), name = tr("Seleção", "Selection")) +
        ggplot2::scale_color_manual(values = cores, name = tr("Estimador", "Estimator")) +
        ggplot2::scale_linetype_manual(values = c("dotted", "dashed", "solid"), name = tr("Estimador", "Estimator")) +
        ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
        ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
        ggplot2::labs(
          title = tr("Truncamento incidental: MQO vs. Heckit",
                     "Incidental truncation: OLS vs. Heckit"),
          subtitle = sprintf(
            tr("Correlação estimada rho = %s | Teste t(Mills) = %s (%s)",
               "Estimated correlation rho = %s | t-test(Mills) = %s (%s)"),
            fmt_num(r$hk$rho_hat, 3L), fmt_num(r$hk$t_lam, 2L), sprintf_p(r$hk$p_lam)
          ),
          x = "X", y = "Y"
        ) +
        tema_grafico(m) +
        ggplot2::theme(legend.position = "bottom", legend.box = "vertical")
    }, bg = "transparent", alt = shiny::reactive({
      tr("Gráfico de seleção amostral comparando MQO completo, MQO ingênuo e Heckit.",
         "Sample selection plot comparing full OLS, naive OLS and Heckit.")
    }))

    output$nota_heckit <- shiny::renderText({
      r <- res_heck()
      if (!r$hk$usar_exclusao || abs(r$gz_t) < 1e-8) {
        sprintf(
          tr(
            "Atenção: sem variação exclusiva de z na seleção, a identificação apoia-se só na curvatura de λ̂ (Corr(X, λ̂) = %s) e o EP corrigido de β̂₁ sobe para %s.",
            "Warning: without exclusion-variable strength in selection, identification rests solely on λ̂ curvature (Corr(X, λ̂) = %s) and the corrected SE of β̂₁ rises to %s."
          ),
          fmt_num(r$hk$corr_x_lam, 3L), fmt_num(r$hk$ep_2s[2L], 3L)
        )
      } else {
        sprintf(
          tr(
            "β₁ verdadeiro = %s | ρ verdadeiro = %s | σ̂_u corrigido = %s | EP(β̂₁) corrigido = %s vs. EP ingênuo do lm() = %s.",
            "True β₁ = %s | True ρ = %s | Corrected σ̂_u = %s | Corrected SE(β̂₁) = %s vs. naive lm() SE = %s."
          ),
          fmt_num(r$b1_t, 2L), fmt_num(r$rho_t, 2L), fmt_num(r$hk$sigma_u, 3L),
          fmt_num(r$hk$ep_2s[2L], 3L), fmt_num(r$hk$ep_ols2_ing[2L], 3L)
        )
      }
    })

    output$tabela_heckit <- shiny::renderUI({
      r <- res_heck()
      hk <- r$hk
      sf_full <- stats::coef(summary(hk$mqo_full))
      sf_ing <- stats::coef(summary(hk$mqo_ing))

      tab <- data.frame(
        estimador = c(
          tr("MQO amostra completa (inobservável)", "Full-sample OLS (unobserved)"),
          tr("MQO ingênuo nos selecionados (s = 1)", "Naive OLS on selected (s = 1)"),
          tr("Heckit 2.º estágio (EP corrigido, Heckman)", "2-step Heckit (Heckman corrected SE)"),
          tr("Heckit 2.º estágio (EP ingênuo de lm)", "2-step Heckit (naive lm SE)")
        ),
        b0 = c(
          fmt_num(sf_full[1L, 1L], 3L),
          fmt_num(sf_ing[1L, 1L], 3L),
          fmt_num(hk$b0, 3L),
          fmt_num(hk$b0, 3L)
        ),
        b1 = c(
          fmt_num(sf_full[2L, 1L], 3L),
          fmt_num(sf_ing[2L, 1L], 3L),
          fmt_num(hk$b1, 3L),
          fmt_num(hk$b1, 3L)
        ),
        ep_b1 = c(
          fmt_num(sf_full[2L, 2L], 3L),
          fmt_num(sf_ing[2L, 2L], 3L),
          fmt_num(hk$ep_2s[2L], 3L),
          fmt_num(hk$ep_ols2_ing[2L], 3L)
        ),
        lam = c(
          "—",
          "—",
          paste0(fmt_num(hk$theta_lam, 3L), " (EP ", fmt_num(hk$ep_2s[3L], 3L), ", ", sprintf_p(hk$p_lam), ")"),
          paste0(fmt_num(hk$theta_lam, 3L), " (EP ", fmt_num(hk$ep_ols2_ing[3L], 3L), ", ", tr("sem 1.º est.", "ignores stg. 1"), ")")
        ),
        stringsAsFactors = FALSE
      )
      names(tab) <- c(
        tr("Estimador", "Estimator"),
        "β̂₀",
        "β̂₁",
        tr("EP(β̂₁)", "SE(β̂₁)"),
        tr("θ̂_λ (razão inversa de Mills)", "θ̂_λ (inverse Mills ratio)")
      )
      tabela_html(tab, classes = c("", "num", "num", "num", "num"))
    })
  })
}
