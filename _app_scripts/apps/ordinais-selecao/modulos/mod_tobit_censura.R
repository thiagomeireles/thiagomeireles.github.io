# =============================================================================
# Script:  mod_tobit_censura.R (Aba 3: Tobit, censura à direita e truncamento)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-29 (v0.3)
#
# Entrada:
#   - _app_scripts/apps/ordinais-selecao/modulos/dados.R
# Saída:
#   - UI e server da comparação entre solução de canto (Tobit, APE vs. MQO e
#     COP, mais desvio em duas partes de Cragg), censura à direita e truncamento
# =============================================================================

mod_tobit_censura_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 320,
      shiny::radioButtons(
        ns("tipo_ldv"),
        tr("Mecanismo da variável limitada", "Limited-variable mechanism"),
        choices = stats::setNames(
          c("canto", "censura", "truncamento"),
          c(
            tr("Solução de canto (Tobit: y = max(0, y*))", "Corner solution (Tobit: y = max(0, y*))"),
            tr("Censura à direita (w = min(y*, c))", "Right censoring (w = min(y*, c))"),
            tr("Truncamento à direita (observa só y* ≤ c)", "Right truncation (observe only y* ≤ c)")
          )
        ),
        selected = "canto"
      ),
      shiny::sliderInput(
        ns("n_obs"),
        tr("Tamanho da amostra latente (n)", "Latent sample size (n)"),
        min = 120L, max = 600L, value = 300L, step = 60L
      ),
      shiny::sliderInput(
        ns("b0_true"),
        tr("Intercepto verdadeiro (β₀)", "True intercept (β₀)"),
        min = -1.5, max = 2.5, value = 0.5, step = 0.1
      ),
      shiny::sliderInput(
        ns("b1_true"),
        tr("Inclinação verdadeira (β₁)", "True slope (β₁)"),
        min = 0.2, max = 2.5, value = 1.5, step = 0.1
      ),
      shiny::sliderInput(
        ns("sigma_true"),
        tr("Desvio padrão latente (σ)", "Latent std. deviation (σ)"),
        min = 0.5, max = 2.5, value = 1.5, step = 0.1
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == 'canto'", ns("tipo_ldv")),
        shiny::sliderInput(
          ns("desvio_hurdle"),
          tr("Desvio em duas partes na participação (Δγ)", "Two-part participation shift (Δγ)"),
          min = -2.4, max = 1.6, value = 0.0, step = 0.2
        ),
        shiny::checkboxInput(
          ns("mostrar_cop"),
          tr("Sobrepor E(y | y > 0, x) (condicional aos positivos)", "Overlay E(y | y > 0, x) (conditional on positive)"),
          value = FALSE
        )
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] != 'canto'", ns("tipo_ldv")),
        shiny::sliderInput(
          ns("limite_c"),
          tr("Limiar de corte (c)", "Cutoff threshold (c)"),
          min = 0.5, max = 4.0, value = 2.0, step = 0.1
        )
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
        title = shiny::textOutput(ns("lbl_vb1")),
        value = shiny::textOutput(ns("vb_frac")),
        theme = "primary"
      ),
      bslib::value_box(
        title = shiny::textOutput(ns("lbl_vb2")),
        value = shiny::textOutput(ns("vb_b1_mle")),
        theme = "info"
      ),
      bslib::value_box(
        title = tr("β̂₁ (MQO na amostra)", "β̂₁ (sample OLS)"),
        value = shiny::textOutput(ns("vb_b1_mqo")),
        theme = "primary"
      ),
      bslib::value_box(
        title = shiny::textOutput(ns("lbl_vb4")),
        value = shiny::textOutput(ns("vb_extra")),
        theme = "info"
      )
    ),
    bslib::card(
      bslib::card_header(tr("Dados observados, fronteira e curvas de esperança condicional", "Observed data, boundary and conditional expectation curves")),
      bslib::card_body(
        shiny::plotOutput(ns("grafico_tobit"), height = "370px"),
        shiny::p(class = "text-muted small mb-0", shiny::textOutput(ns("nota_tobit")))
      )
    ),
    bslib::card(
      bslib::card_header(tr("Parâmetros latentes e efeitos sobre o desfecho observado", "Latent parameters and effects on the observed outcome")),
      bslib::card_body(shiny::uiOutput(ns("tabela_tobit")))
    ),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header(rotulo_entenda()),
        bslib::card_body(
          shiny::p(tr(
            "Dados empilhados num limite surgem por mecanismos econômicos ou de coleta distintos, e a escolha do estimador depende de qual objeto se pretende recuperar. Na solução de canto (Tobin, 1958; Wooldridge, 2013, seção 17.2), y = max(0, y*) representa uma decisão observada (como zero horas trabalhadas em 325 de 753 mulheres no Exemplo 17.2, MROZ): y* é apenas um índice auxiliar, e o interesse recai sobre E(y | x) = Φ(xβ/σ)xβ + σφ(xβ/σ) (eq. 17.25) e E(y | y > 0, x) = xβ + σλ(xβ/σ) (eq. 17.24). Por isso, β̂₁ não deve ser comparado diretamente ao MQO; compara-se o efeito parcial médio APE = [n⁻¹ Σ Φ(xᵢβ̂/σ̂)]β̂₁ (eq. 17.30), que costuma ficar próximo da inclinação de MQO em toda a amostra (Angrist e Pischke, 2009, seção 3.4.2, Tabela 3.4.2), evitando contudo as previsões negativas do ajuste linear.",
            "Boundary pileups arise from distinct behavioral or data-collection mechanisms, and choosing an estimator depends on the target estimand. In a corner-solution response (Tobin, 1958; Wooldridge, 2013, sec. 17.2), y = max(0, y*) records an actual choice (such as zero hours worked for 325 of 753 women in Example 17.2, MROZ): y* is an auxiliary index, while substantive interest lies in E(y | x) = Φ(xβ/σ)xβ + σφ(xβ/σ) (eq. 17.25) and E(y | y > 0, x) = xβ + σλ(xβ/σ) (eq. 17.24). Consequently, β̂₁ must not be compared directly against OLS; the relevant comparison is the average partial effect APE = [n⁻¹ Σ Φ(xᵢβ̂/σ̂)]β̂₁ (eq. 17.30), which typically sits close to full-sample OLS (Angrist and Pischke, 2009, sec. 3.4.2, Table 3.4.2) while avoiding negative linear predictions."
          )),
          shiny::p(tr(
            "Já na censura à direita (w = min(y*, c), Wooldridge, seção 17.4, como as 893 de 1.445 durações até reincidência censuradas no Exemplo 17.4 ou o tempo até adoção via CCDF em McElreath, 2020, seção 11.4) e no truncamento (observam-se x e y apenas se y* ≤ c, como o teto de 1,5 linha de pobreza em Hausman e Wise, 1977), a variável verdadeira de interesse é o próprio y*. Nesses dois regimes de coleta incompleta, o MQO sofre viés de atenuação em direção a zero, enquanto a máxima verossimilhança normal recupera β₁ diretamente.",
            "By contrast, under right censoring (w = min(y*, c), Wooldridge, sec. 17.4, such as the 893 of 1,445 censored durations to recidivism in Example 17.4 or time-to-adoption via CCDF in McElreath, 2020, sec. 11.4) and truncation (neither x nor y is observed when y* > c, as with the 1.5 poverty-line cutoff in Hausman and Wise, 1977), the true quantity of interest is y* itself. Under both incomplete-observability regimes, OLS suffers attenuation bias toward zero, whereas normal MLE directly recovers β₁."
          )),
          shiny::p(shiny::strong(tr("Experimente: ", "Try it: ")), tr(
            "(1) na solução de canto, reduza β₀ para −1,0 e ative E(y | y > 0, x): o APE do Tobit acompanha o MQO global (perto de 0,49), enquanto o MQO restrito a y > 0 (COP, perto de 0,66) não estima nenhuma das duas quantidades de interesse, nem β₁ = 1,5 nem o efeito médio sobre E(y | y > 0, x) (perto de 0,44), porque a subamostra positiva muda com x; (2) mova Δγ para −2,0 para inverter o sinal da participação em relação à intensidade positiva (Cragg, 1971; Wooldridge, p. 603) e veja o Tobit ser puxado para baixo até errar o sinal de β₁, enquanto β̂₁/σ̂ descola do Probit; e (3) mude para censura ou truncamento e baixe c para 1,0: o MQO cai para perto de 0,9 contra β₁ = 1,5, enquanto o MLE recupera β₁.",
            "(1) under corner solution, lower β₀ to −1.0 and turn on E(y | y > 0, x): Tobit's APE tracks full-sample OLS (near 0.49), whereas OLS restricted to y > 0 (COP, near 0.66) estimates neither quantity of interest, neither β₁ = 1.5 nor the average effect on E(y | y > 0, x) (near 0.44), because the positive subsample changes with x; (2) move Δγ to −2.0 to flip the participation sign against positive intensity (Cragg, 1971; Wooldridge, p. 603) and watch single-index Tobit get pulled negative while β̂₁/σ̂ diverges from Probit; and (3) switch to censoring or truncation and lower c to 1.0: OLS drops to about 0.9 against β₁ = 1.5, while MLE recovers β₁."
          ))
        )
      ),
      cartao_cuidados(
        tr("Cuidados", "Watch out"),
        stats::setNames(
          list(
            tr(
              "restringir o MQO aos casos com y > 0 (conditional-on-positive, COP) condiciona num desfecho pós-tratamento (mau controle) e omite σλ(xβ/σ), gerando viés de seleção mesmo se X fosse aleatorizado (Angrist e Pischke, 2009, seção 3.4.2, eq. 3.4.5).",
              "restricting OLS to y > 0 observations (conditional-on-positive, COP) conditions on a post-treatment outcome (bad control) and omits σλ(xβ/σ), inducing selection bias even if X were randomized (Angrist and Pischke, 2009, sec. 3.4.2, eq. 3.4.5)."
            ),
            tr(
              "o Tobit impõe que o mesmo índice governe P(y > 0 | x) e E(y | y > 0, x); quando β̂₁/σ̂ diverge do coeficiente Probit γ̂₁, modelos hurdle em duas partes (Cragg, 1971; Wooldridge, 2013, p. 603) são mais adequados.",
              "Tobit forces one index to govern both P(y > 0 | x) and E(y | y > 0, x); when β̂₁/σ̂ diverges from the Probit slope γ̂₁, two-part hurdle models (Cragg, 1971; Wooldridge, 2013, p. 603) are preferable."
            ),
            tr(
              "descartar durações censuradas enviesa a taxa estimada (McElreath, 2020, seção 11.4), e os EMVs de Tobit, censura e truncamento exigem normalidade e homocedasticidade de u para consistência (Wooldridge, 2013, seção 17.4).",
              "dropping censored durations biases rate estimates (McElreath, 2020, sec. 11.4), and Tobit, censored and truncated normal MLEs all require normality and homoscedasticity of u for consistency (Wooldridge, 2013, sec. 17.4)."
            ),
            tr(
              "os livros divergem sobre o Tobit de canto. Wooldridge (2013, seção 17.2) o usa como modelo de E(y | x) quando os zeros são escolhas reais; Angrist e Pischke (2009, seção 3.4.2) consideram y* um construto artificial nesse caso, reservam o Tobit para censura verdadeira (como o topcoding de renda) e, como os efeitos marginais da Tabela 3.4.2 quase coincidem com o MQO, preferem o MQO.",
              "the books disagree on the corner-solution Tobit. Wooldridge (2013, sec. 17.2) uses it to model E(y | x) when zeros are actual choices; Angrist and Pischke (2009, sec. 3.4.2) regard y* as an artificial construct in that case, reserve Tobit for genuine censoring (such as income topcoding) and, since the marginal effects in Table 3.4.2 nearly match OLS, prefer OLS."
            )
          ),
          c(
            tr("Armadilha COP (y > 0)", "COP trap (y > 0)"),
            tr("Índice único vs. duas partes", "Single index vs. hurdle"),
            tr("Censura e normalidade", "Censoring & normality"),
            tr("Wooldridge × Angrist e Pischke", "Wooldridge vs. Angrist and Pischke")
          )
        )
      )
    )
  )
}

mod_tobit_censura_server <- function(id, modo) {
  shiny::moduleServer(id, function(input, output, session) {
    gatilho <- shiny::reactiveVal(0L)
    shiny::observeEvent(input$sortear, {
      gatilho(gatilho() + 1L)
    })

    n_deb <- shiny::debounce(shiny::reactive(input$n_obs), 200)
    b0_deb <- shiny::debounce(shiny::reactive(input$b0_true), 200)
    b1_deb <- shiny::debounce(shiny::reactive(input$b1_true), 200)
    sig_deb <- shiny::debounce(shiny::reactive(input$sigma_true), 200)
    c_deb <- shiny::debounce(shiny::reactive(input$limite_c), 200)
    dh_deb <- shiny::debounce(shiny::reactive(input$desvio_hurdle), 200)

    base_lat <- shiny::reactive({
      gatilho()
      gerar_base_tobit(n_max = 600L)
    })

    res_ldv <- shiny::reactive({
      tipo <- input$tipo_ldv
      n_lat <- n_deb()
      b0 <- b0_deb(); b1 <- b1_deb(); sig <- sig_deb()
      lim_c <- if (identical(tipo, "canto")) 2.0 else c_deb()
      dh <- if (identical(tipo, "canto")) dh_deb() else 0.0
      shiny::req(
        tipo %in% c("canto", "censura", "truncamento"),
        is.finite(n_lat), is.finite(b0), is.finite(b1), is.finite(sig),
        is.finite(lim_c), is.finite(dh)
      )
      n_int <- as.integer(n_lat)

      df <- construir_dados_tobit(
        base_lat(), n = n_int, b0 = b0, b1 = b1, sigma = sig,
        limite_c = lim_c, tipo = tipo, desvio_hurdle = dh
      )
      n_livres <- if (identical(tipo, "truncamento")) nrow(df) else sum(df$cens == 0L)
      shiny::validate(shiny::need(
        nrow(df) >= 12L && n_livres >= 8L,
        tr(
          "Poucas observações não limitadas com esses parâmetros. Aumente n ou suavize o limiar/intercepto.",
          "Too few unconstrained observations under these settings. Increase n or relax the cutoff/intercept."
        )
      ))

      x_grid <- seq(-2.8, 2.8, length.out = 140L)

      if (identical(tipo, "canto")) {
        mod <- ajustar_tobit(df$x, df$y)
        pred <- predizer_tobit(mod, x_grid)
        list(tipo = tipo, n_lat = n_int, df = df, mod = mod, pred = pred, x_grid = x_grid,
             b0_t = b0, b1_t = b1, sig_t = sig, dh = dh)
      } else if (identical(tipo, "censura")) {
        mod <- ajustar_censurada_dir(df$x, df$y, df$cens)
        list(tipo = tipo, n_lat = n_int, df = df, mod = mod, x_grid = x_grid, lim_c = lim_c,
             b0_t = b0, b1_t = b1, sig_t = sig)
      } else {
        mod <- ajustar_truncada_dir(df$x, df$y, limite_c = lim_c)
        list(tipo = tipo, n_lat = n_int, df = df, mod = mod, x_grid = x_grid, lim_c = lim_c,
             b0_t = b0, b1_t = b1, sig_t = sig)
      }
    })

    output$lbl_vb1 <- shiny::renderText({
      t <- input$tipo_ldv
      if (identical(t, "canto")) tr("Fração em zero (y = 0)", "Share at zero (y = 0)")
      else if (identical(t, "censura")) tr("Fração censurada (y* ≥ c)", "Censored share (y* ≥ c)")
      else tr("Amostra retida (n_obs)", "Retained sample (n_obs)")
    })

    output$lbl_vb2 <- shiny::renderText({
      t <- input$tipo_ldv
      if (identical(t, "canto")) tr("APE do Tobit em E(y | x)", "Tobit APE on E(y | x)")
      else tr("β̂₁ (MLE correto)", "β̂₁ (correct MLE)")
    })

    output$lbl_vb4 <- shiny::renderText({
      t <- input$tipo_ldv
      if (identical(t, "canto")) tr("β̂₁ latente (Tobit y*)", "Latent β̂₁ (Tobit y*)")
      else tr("σ̂ estimado (MLE)", "Estimated σ̂ (MLE)")
    })

    output$vb_frac <- shiny::renderText({
      r <- res_ldv()
      if (identical(r$tipo, "canto")) fmt_pct(r$mod$frac_zero, 1L)
      else if (identical(r$tipo, "censura")) fmt_pct(r$mod$frac_cens, 1L)
      else paste0(nrow(r$df), " / ", r$n_lat)
    })

    output$vb_b1_mle <- shiny::renderText({
      r <- res_ldv()
      if (identical(r$tipo, "canto")) fmt_num(r$mod$ape_b1, 3L) else fmt_num(r$mod$b1, 3L)
    })

    output$vb_b1_mqo <- shiny::renderText({
      r <- res_ldv()
      mqo <- if (identical(r$tipo, "censura")) r$mod$mqo_todos else r$mod$mqo
      fmt_num(unname(stats::coef(mqo)[2L]), 3L)
    })

    output$vb_extra <- shiny::renderText({
      r <- res_ldv()
      if (identical(r$tipo, "canto")) fmt_num(r$mod$b1, 3L) else fmt_num(r$mod$sigma, 3L)
    })

    output$grafico_tobit <- shiny::renderPlot({
      r <- res_ldv()
      m <- modo()
      pal <- paleta_modo(m)

      if (identical(r$tipo, "canto")) {
        df_pt <- r$df
        df_pt$status <- factor(
          ifelse(df_pt$cens == 1L, tr("Zero (y = 0)", "Zero (y = 0)"), tr("Positivo (y > 0)", "Positive (y > 0)")),
          levels = c(tr("Zero (y = 0)", "Zero (y = 0)"), tr("Positivo (y > 0)", "Positive (y > 0)"))
        )

        mqo_cf <- stats::coef(r$mod$mqo)
        usar_cop <- isTRUE(input$mostrar_cop)
        n_curvas <- if (usar_cop) 4L else 3L
        cores <- cores_viridis(n_curvas, modo = m)

        rot_base <- c(
          tr("Latente E(y* | x)", "Latent E(y* | x)"),
          tr("Tobit E(y | x)", "Tobit E(y | x)"),
          if (usar_cop) tr("Tobit E(y | y > 0, x)", "Tobit E(y | y > 0, x)") else NULL,
          tr("MQO", "OLS")
        )
        y_vals <- c(
          r$pred$y_star,
          r$pred$ey_inc,
          if (usar_cop) r$pred$ey_pos else NULL,
          mqo_cf[1L] + mqo_cf[2L] * r$x_grid
        )
        lt_vals <- if (usar_cop) c("dotted", "solid", "twodash", "dashed") else c("dotted", "solid", "dashed")

        df_lin <- data.frame(
          x = rep(r$x_grid, times = n_curvas),
          y = y_vals,
          curva = factor(rep(rot_base, each = length(r$x_grid)), levels = rot_base)
        )

        ggplot2::ggplot() +
          ggplot2::geom_hline(yintercept = 0, linetype = "dotted", color = pal$neutro, linewidth = 0.6) +
          ggplot2::geom_point(data = df_pt, ggplot2::aes(x = x, y = y, shape = status), color = pal$secundario, alpha = 0.5, size = 1.9) +
          ggplot2::geom_line(data = df_lin, ggplot2::aes(x = x, y = y, color = curva, linetype = curva), linewidth = 1.15) +
          ggplot2::scale_color_manual(values = cores, name = tr("Curva", "Curve")) +
          ggplot2::scale_linetype_manual(values = lt_vals, name = tr("Curva", "Curve")) +
          ggplot2::scale_shape_manual(values = c(4, 16), name = tr("Observação", "Observation")) +
          ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          ggplot2::labs(
            title = tr("Solução de canto (Tobit): esperanças e MQO",
                       "Corner solution (Tobit): expectations and OLS"),
            subtitle = sprintf(
              tr("Fator APE = %s | Razão Tobit (b1/sigma) = %s vs. Probit = %s | Previsões MQO < 0: %d",
                 "APE scale = %s | Tobit ratio (b1/sigma) = %s vs. Probit = %s | OLS fitted < 0: %d"),
              fmt_num(r$mod$escala_ape, 3L), fmt_num(r$mod$razao_tobit, 3L),
              fmt_num(r$mod$probit_g1, 3L), r$mod$n_neg_mqo
            ),
            x = "X", y = "Y"
          ) +
          tema_grafico(m) +
          ggplot2::theme(legend.position = "bottom", legend.box = "vertical")
      } else {
        cores <- cores_viridis(3L, modo = m)
        df_pt <- r$df
        df_pt$status <- factor(
          ifelse(df_pt$cens == 1L, tr("Censurado (w = c)", "Censored (w = c)"), tr("Observado", "Observed")),
          levels = c(tr("Observado", "Observed"), tr("Censurado (w = c)", "Censored (w = c)"))
        )
        mqo_cf <- if (identical(r$tipo, "censura")) stats::coef(r$mod$mqo_todos) else stats::coef(r$mod$mqo)
        rot_c <- c(
          tr("Reta verdadeira", "True line"),
          tr("MLE correto", "Correct MLE"),
          tr("MQO ingênuo", "Naive OLS")
        )
        df_lin <- data.frame(
          x = rep(r$x_grid, times = 3L),
          y = c(r$b0_t + r$b1_t * r$x_grid, r$mod$b0 + r$mod$b1 * r$x_grid, mqo_cf[1L] + mqo_cf[2L] * r$x_grid),
          curva = factor(rep(rot_c, each = length(r$x_grid)), levels = rot_c)
        )

        ggplot2::ggplot() +
          ggplot2::geom_hline(yintercept = r$lim_c, linetype = "dotted", color = pal$secundario, linewidth = 0.8) +
          ggplot2::geom_point(data = df_pt, ggplot2::aes(x = x, y = y, shape = status), color = pal$secundario, alpha = 0.5, size = 1.9) +
          ggplot2::geom_line(data = df_lin, ggplot2::aes(x = x, y = y, color = curva, linetype = curva), linewidth = 1.15) +
          ggplot2::scale_color_manual(values = cores, name = tr("Curva", "Curve")) +
          ggplot2::scale_linetype_manual(values = c("dotted", "solid", "dashed"), name = tr("Curva", "Curve")) +
          ggplot2::scale_shape_manual(values = c(16, 4), name = tr("Observação", "Observation")) +
          ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          ggplot2::labs(
            title = if (identical(r$tipo, "censura")) {
              tr("Censura à direita: MLE normal vs. MQO",
                 "Right censoring: normal MLE vs. OLS")
            } else {
              tr("Truncamento à direita: MLE truncado vs. MQO",
                 "Right truncation: truncated MLE vs. OLS")
            },
            subtitle = sprintf(
              tr("Limiar c = %s | Inclinação verdadeira = %s", "Cutoff c = %s | True slope = %s"),
              fmt_num(r$lim_c, 1L), fmt_num(r$b1_t, 2L)
            ),
            x = "X", y = "Y"
          ) +
          tema_grafico(m) +
          ggplot2::theme(legend.position = "bottom", legend.box = "vertical")
      }
    }, bg = "transparent", alt = shiny::reactive({
      tr("Gráfico de dispersão com linhas ajustadas para Tobit, censura ou truncamento.",
         "Scatter plot with fitted lines for Tobit, censoring or truncation.")
    }))

    output$nota_tobit <- shiny::renderText({
      r <- res_ldv()
      if (identical(r$tipo, "canto")) {
        b_cop <- if (!is.null(r$mod$mqo_pos)) fmt_num(unname(stats::coef(r$mod$mqo_pos)[2L]), 3L) else "—"
        msg <- sprintf(
          tr(
            "PEA em E(y | x) = %s | APE em E(y | x) = %s | APE em E(y | y > 0, x) = %s | MQO restrito a y > 0 (COP) = %s | Log-verossimilhança Tobit = %s.",
            "PEA on E(y | x) = %s | APE on E(y | x) = %s | APE on E(y | y > 0, x) = %s | OLS restricted to y > 0 (COP) = %s | Tobit log-likelihood = %s."
          ),
          fmt_num(r$mod$pea_b1, 3L), fmt_num(r$mod$ape_b1, 3L),
          fmt_num(r$mod$ape_cond, 3L), b_cop, fmt_num(r$mod$log_lik, 2L)
        )
        if (abs(r$dh) > 1e-8) {
          paste0(
            msg,
            tr(
              " Atenção: Δγ ≠ 0 ativa um processo em duas partes (Cragg, 1971), violando o índice único do Tobit.",
              " Note: Δγ ≠ 0 activates a two-part hurdle DGP (Cragg, 1971), violating Tobit's single-index restriction."
            )
          )
        } else {
          msg
        }
      } else if (identical(r$tipo, "censura")) {
        b_obs <- if (!is.null(r$mod$mqo_obs)) fmt_num(unname(stats::coef(r$mod$mqo_obs)[2L]), 3L) else "—"
        sprintf(
          tr(
            "MQO descartando censurados dá β̂₁ = %s (atenuado, como no truncamento) | Log-verossimilhança censurada = %s.",
            "OLS dropping censored points gives β̂₁ = %s (attenuated, as under truncation) | Censored log-likelihood = %s."
          ),
          b_obs, fmt_num(r$mod$log_lik, 2L)
        )
      } else {
        n_desc <- r$n_lat - nrow(r$df)
        sprintf(
          tr(
            "Foram excluídos antes da amostra %d de %d casos acima de c (nem x nem y observados) | Log-verossimilhança truncada = %s.",
            "Excluded prior to sampling %d of %d cases above c (neither x nor y observed) | Truncated log-likelihood = %s."
          ),
          n_desc, r$n_lat, fmt_num(r$mod$log_lik, 2L)
        )
      }
    })

    output$tabela_tobit <- shiny::renderUI({
      r <- res_ldv()
      mqo <- if (identical(r$tipo, "censura")) r$mod$mqo_todos else r$mod$mqo
      cf_mqo <- stats::coef(summary(mqo))

      if (identical(r$tipo, "canto")) {
        cf_cop <- if (!is.null(r$mod$mqo_pos)) stats::coef(summary(r$mod$mqo_pos)) else NULL
        tab <- data.frame(
          quantidade = c(
            tr("β₀ (índice latente y*)", "β₀ (latent index y*)"),
            tr("β₁ (índice latente y*)", "β₁ (latent index y*)"),
            tr("σ (desvio padrão latente)", "σ (latent std. deviation)"),
            tr("Efeito médio em E(y | x): APE vs. MQO", "Average effect on E(y | x): APE vs. OLS"),
            tr("Efeito em y > 0: APE cond. vs. MQO (COP)", "Effect on y > 0: cond. APE vs. OLS (COP)")
          ),
          verdadeiro = c(
            fmt_num(r$b0_t, 3L),
            fmt_num(r$b1_t, 3L),
            fmt_num(r$sig_t, 3L),
            tr("escala observada y", "observed scale y"),
            tr("subamostra y > 0", "y > 0 subsample")
          ),
          tobit_mle = c(
            fmt_num(r$mod$b0, 3L),
            fmt_num(r$mod$b1, 3L),
            fmt_num(r$mod$sigma, 3L),
            fmt_num(r$mod$ape_b1, 3L),
            fmt_num(r$mod$ape_cond, 3L)
          ),
          ep_tobit = c(
            fmt_num(r$mod$se_b0, 3L),
            fmt_num(r$mod$se_b1, 3L),
            fmt_num(r$mod$se_sigma, 3L),
            "—",
            "—"
          ),
          mqo_col = c(
            fmt_num(unname(cf_mqo[1L, 1L]), 3L),
            tr("(não comparável a y*)", "(not comparable to y*)"),
            fmt_num(stats::sigma(mqo), 3L),
            paste0(fmt_num(unname(cf_mqo[2L, 1L]), 3L), " (EP ", fmt_num(unname(cf_mqo[2L, 2L]), 3L), ")"),
            if (!is.null(cf_cop)) paste0(fmt_num(unname(cf_cop[2L, 1L]), 3L), " (EP ", fmt_num(unname(cf_cop[2L, 2L]), 3L), ")") else "—"
          ),
          stringsAsFactors = FALSE
        )
        names(tab) <- c(
          tr("Quantidade", "Quantity"),
          tr("Verdadeiro / alvo", "True / target"),
          tr("Tobit (MLE)", "Tobit (MLE)"),
          tr("EP (MLE)", "SE (MLE)"),
          tr("MQO", "OLS")
        )
        return(tabela_html(tab, classes = c("", "num", "num", "num", "num")))
      }

      tab <- data.frame(
        parametro = c(
          tr("Intercepto (β₀)", "Intercept (β₀)"),
          tr("Inclinação (β₁)", "Slope (β₁)"),
          tr("Desvio padrão (σ)", "Std. deviation (σ)")
        ),
        verdadeiro = c(fmt_num(r$b0_t, 3L), fmt_num(r$b1_t, 3L), fmt_num(r$sig_t, 3L)),
        mle = c(fmt_num(r$mod$b0, 3L), fmt_num(r$mod$b1, 3L), fmt_num(r$mod$sigma, 3L)),
        ep = c(fmt_num(r$mod$se_b0, 3L), fmt_num(r$mod$se_b1, 3L), fmt_num(r$mod$se_sigma, 3L)),
        mqo = c(
          fmt_num(unname(cf_mqo[1L, 1L]), 3L),
          paste0(fmt_num(unname(cf_mqo[2L, 1L]), 3L), " (EP ", fmt_num(unname(cf_mqo[2L, 2L]), 3L), ")"),
          fmt_num(stats::sigma(mqo), 3L)
        ),
        stringsAsFactors = FALSE
      )
      names(tab) <- c(
        tr("Parâmetro", "Parameter"),
        tr("Verdadeiro", "True"),
        tr("MLE correto", "Correct MLE"),
        tr("EP (MLE)", "SE (MLE)"),
        tr("MQO ingênuo", "Naive OLS")
      )
      tabela_html(tab, classes = c("", "num", "num", "num", "num"))
    })
  })
}
