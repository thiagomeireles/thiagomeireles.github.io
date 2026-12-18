# =============================================================================
# Script:  mod_prng_inversa.R (Aba 1: gerador congruencial linear e método da
#          transformação inversa)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-02
#
# Entrada:
#   - objetos e funções de _app_scripts/apps/simulacao-bootstrap/modulos/dados.R
# Saída:
#   - funções mod_prng_inversa_ui() e mod_prng_inversa_server()
# =============================================================================

texto_prng_inversa <- function() {
  tr(
    shiny::withMathJax(
      shiny::p(
        "Computadores executam aritmética determinística e, sem fonte física externa, não produzem aleatoriedade",
        "genuína. Na simulação estatística, recorre-se a sequências pseudoaleatórias em \\((0, 1)\\) que imitam",
        "sorteios independentes de \\(U(0, 1)\\) e asseguram reprodutibilidade exata sempre que a semente \\(x_0\\)",
        "é fixada (Morettin e Bussab, seção 9.1). No gerador congruencial linear, cada inteiro é obtido por",
        "\\(x_{k+1} = (a x_k + c) \\bmod m\\) e reescalado como \\(u_k = x_k / m\\) (seção 9.1, Problemas 1 e 2);",
        "no entanto, a qualidade da sequência depende diretamente de \\((a, c, m)\\), uma vez que constantes mal",
        "escolhidas produzem ciclos curtos ou confinam os pares consecutivos \\((u_k, u_{k+1})\\) a poucas retas",
        "paralelas mesmo quando a distribuição marginal parece uniforme (Marsaglia, 1968)."
      ),
      shiny::p(
        "Dispondo de uma sequência uniforme confiável, entra a transformação integral de probabilidade: se \\(X\\)",
        "tem f.d.a. contínua \\(F_X\\), então \\(F_X(X) \\sim U(0, 1)\\) (Morettin e Bussab, seção 9.2, Teo. 9.1;",
        "Casella e Berger, Teo. 2.1.10). Lido no sentido inverso, o resultado gera qualquer distribuição-alvo a",
        "partir de \\(U \\sim U(0, 1)\\) pela inversa generalizada",
        "\\(X = F_X^{-1}(U) = \\inf\\{x : F_X(x) \\ge U\\}\\) (Casella e Berger, eqs. 2.1.13 e 5.6.7; Morettin e",
        "Bussab, eqs. 9.1 e 9.2): na exponencial de média \\(\\beta\\), \\(F_X(x) = 1 - e^{-x/\\beta}\\) conduz a",
        "\\(X = -\\beta \\ln(1 - U)\\) (Morettin e Bussab, seção 9.3, Ex. 9.10; Casella e Berger, Ex. 5.6.3); já em",
        "variáveis discretas como Poisson e binomial, os patamares de \\(F_X\\) concentram todo \\(U\\) pertencente",
        "a \\((F_X(x_{i-1}), F_X(x_i)]\\) sobre \\(x_i\\), com probabilidade igual ao salto \\(P(X = x_i)\\)",
        "(Morettin e Bussab, seção 9.5, Problemas 19 e 20)."
      ),
      shiny::p(
        shiny::strong("Experimente:"),
        "mantenha a exponencial com \\(\\beta = 2\\) e alterne do gerador de período longo para o de retas paralelas",
        "e, em seguida, para o de ciclo curto. O diagrama de pares \\((u_k, u_{k+1})\\) expõe de imediato o",
        "reticulado determinístico e, no ciclo curto, abre lacunas visíveis no histograma da variável transformada."
      )
    ),
    shiny::withMathJax(
      shiny::p(
        "Computers execute deterministic arithmetic and, without external physical hardware, do not generate genuine",
        "randomness. Statistical simulation instead relies on pseudorandom sequences in \\((0, 1)\\) that mimic",
        "independent \\(U(0, 1)\\) draws while guaranteeing exact reproducibility whenever the seed \\(x_0\\) is fixed",
        "(Morettin and Bussab, section 9.1). In a linear congruential generator, each integer is computed via",
        "\\(x_{k+1} = (a x_k + c) \\bmod m\\) and scaled as \\(u_k = x_k / m\\) (section 9.1, Problems 1 and 2);",
        "however, sequence quality depends directly on \\((a, c, m)\\), because poorly chosen constants produce short",
        "cycles or confine consecutive pairs \\((u_k, u_{k+1})\\) to a few parallel lines even when the marginal",
        "histogram looks uniform (Marsaglia, 1968)."
      ),
      shiny::p(
        "Given a reliable uniform stream, the probability integral transformation comes in: if \\(X\\) has a",
        "continuous cdf \\(F_X\\), then \\(F_X(X) \\sim U(0, 1)\\) (Morettin and Bussab, section 9.2, Thm. 9.1;",
        "Casella and Berger, Thm. 2.1.10). Read backwards, the result generates any target distribution from",
        "\\(U \\sim U(0, 1)\\): applying the generalized inverse",
        "\\(X = F_X^{-1}(U) = \\inf\\{x : F_X(x) \\ge U\\}\\) (Casella and Berger, eqs. 2.1.13 and 5.6.7; Morettin",
        "and Bussab, eqs. 9.1 and 9.2) gives \\(X = -\\beta \\ln(1 - U)\\) for an exponential with mean \\(\\beta\\) (Morettin",
        "and Bussab, section 9.3, Ex. 9.10; Casella and Berger, Ex. 5.6.3), whereas for discrete models such as the",
        "Poisson and binomial, the flat steps of \\(F_X\\) map every \\(U\\) in \\((F_X(x_{i-1}), F_X(x_i)]\\) onto",
        "\\(x_i\\) with probability equal to the jump \\(P(X = x_i)\\) (Morettin and Bussab, section 9.5, Problems 19 and 20)."
      ),
      shiny::p(
        shiny::strong("Try it:"),
        "keep the exponential with \\(\\beta = 2\\) and switch from the long-period generator to parallel lines and",
        "then to the short cycle. The \\((u_k, u_{k+1})\\) pair plot immediately exposes the deterministic lattice",
        "and, under the short cycle, leaves visible gaps across the transformed histogram."
      )
    )
  )
}

cuidados_prng_inversa <- function() {
  tr(
    c(
      "Uniformidade marginal não implica independência" = paste(
        "o gerador a = 65, c = 1, m = 2.048 percorre todas as 2.048 frações k/m uma vez por período, produzindo média",
        "próxima de 0,5, mas falha em duas dimensões porque u_{k+1} permanece acoplado linearmente a u_k (Marsaglia, 1968)."
      ),
      "Parametrização da exponencial nos livros e no R" = paste(
        "Morettin e Bussab (seção 7.4.3) e Casella e Berger (seção 3.3) parametrizam Exp(β) pela média β (variância β²);",
        "no R, stats::rexp() recebe a taxa rate = 1 / β."
      ),
      "Semente fixa garante reprodutibilidade, não precisão" = paste(
        "alterar a semente x₀ apenas desloca o ponto inicial ao longo do ciclo do gerador (Morettin e Bussab, seção 9.1);",
        "aproximar os momentos simulados dos teóricos requer aumentar n num gerador de período longo (Casella e Berger, seção 5.5)."
      )
    ),
    c(
      "Marginal uniformity does not imply independence" = paste(
        "the generator a = 65, c = 1, m = 2,048 visits all 2,048 fractions k/m once per period, yielding a mean near",
        "0.5, yet fails in two dimensions because u_{k+1} remains linearly tied to u_k (Marsaglia, 1968)."
      ),
      "Exponential parameterization in textbooks vs. R" = paste(
        "Morettin and Bussab (section 7.4.3) and Casella and Berger (section 3.3) parameterize Exp(β) by its mean β",
        "(variance β²), whereas R's stats::rexp() takes rate = 1 / β."
      ),
      "Fixing the seed ensures reproducibility, not precision" = paste(
        "changing the seed x₀ only shifts the starting point along the generator's cycle (Morettin and Bussab, section 9.1);",
        "bringing simulated moments closer to theoretical ones requires increasing n with a long-period generator (Casella and Berger, section 5.5)."
      )
    )
  )
}

mod_prng_inversa_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 315,
      shiny::selectInput(
        ns("preset"), tr("Gerador congruencial linear", "Linear congruential generator"),
        choices = stats::setNames(names(presets_lcg), purrr::map_chr(presets_lcg, "rotulo"))
      ),
      shiny::uiOutput(ns("nota_lcg")),
      shiny::sliderInput(
        ns("semente"), tr("Semente inteira (x₀)", "Integer seed (x₀)"),
        min = 1, max = 500, value = 123, step = 1
      ),
      shiny::sliderInput(
        ns("n_sim"), tr("Tamanho da sequência gerada (n)", "Generated sequence length (n)"),
        min = 50, max = 1500, value = 400, step = 50, sep = sep_milhar()
      ),
      shiny::hr(),
      shiny::selectInput(
        ns("modelo"), tr("Modelo-alvo pela inversa F⁻¹(U)", "Target model via inverse F⁻¹(U)"),
        choices = stats::setNames(names(modelos_inversa), purrr::map_chr(modelos_inversa, "rotulo"))
      ),
      shiny::uiOutput(ns("controle_param"))
    ),
    bslib::layout_columns(
      fill = FALSE,
      bslib::value_box(
        title = tr("Valores distintos na sequência u", "Distinct values in sequence u"),
        value = shiny::textOutput(ns("vb_distintos")),
        shiny::textOutput(ns("vb_distintos_sub")),
        theme = "primary"
      ),
      bslib::value_box(
        title = tr("Média simulada x̄ vs. E(X)", "Simulated mean x̄ vs. E(X)"),
        value = shiny::textOutput(ns("vb_media")),
        shiny::textOutput(ns("vb_media_sub")),
        theme = "info"
      ),
      bslib::value_box(
        title = tr("Fórmula de inversão aplicada", "Inversion formula applied"),
        value = shiny::textOutput(ns("vb_formula")),
        shiny::textOutput(ns("vb_fonte_curta")),
        theme = NULL
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(5, 7)),
      bslib::card(full_screen = TRUE, bslib::card_body(shiny::plotOutput(ns("grafico_pares"), height = "370px"))),
      bslib::card(full_screen = TRUE, bslib::card_body(shiny::plotOutput(ns("grafico_fda"), height = "370px")))
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(full_screen = TRUE, bslib::card_body(shiny::plotOutput(ns("grafico_amostra"), height = "360px"))),
      bslib::card(
        bslib::card_header(tr("Momentos teóricos vs. simulados", "Theoretical vs. simulated moments")),
        bslib::card_body(
          shiny::uiOutput(ns("tabela_momentos")),
          shiny::hr(),
          shiny::uiOutput(ns("leitura_momentos"))
        )
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      bslib::card(bslib::card_header(rotulo_entenda()), bslib::card_body(texto_prng_inversa())),
      cartao_cuidados(tr("Cuidados", "Watch out"), cuidados_prng_inversa())
    )
  )
}

mod_prng_inversa_server <- function(id, modo = shiny::reactive("light")) {
  shiny::moduleServer(id, function(input, output, session) {

    lcg_cfg <- shiny::reactive({
      shiny::req(input$preset)
      presets_lcg[[input$preset]]
    })

    mod_cfg <- shiny::reactive({
      shiny::req(input$modelo)
      modelos_inversa[[input$modelo]]
    })

    output$nota_lcg <- shiny::renderUI({
      shiny::p(class = "small text-muted", lcg_cfg()$nota)
    })

    output$controle_param <- shiny::renderUI({
      m <- mod_cfg()
      id_sl <- paste0("param_", input$modelo)
      val_ant <- shiny::isolate(input[[id_sl]])
      val_ini <- if (!is.null(val_ant) && is.finite(val_ant)) val_ant else m$padrao
      shiny::sliderInput(
        session$ns(id_sl), m$param_rotulo,
        min = m$min, max = m$max, value = val_ini, step = m$passo
      )
    })

    controles_lcg <- shiny::reactive({
      shiny::req(is.finite(input$semente), is.finite(input$n_sim))
      list(semente = input$semente, n_sim = input$n_sim)
    }) |> shiny::debounce(250)

    param_atual <- shiny::reactive({
      m <- mod_cfg()
      val <- input[[paste0("param_", input$modelo)]]
      if (!is.null(val) && is.finite(val)) val else m$padrao
    }) |> shiny::debounce(250)

    seq_u <- shiny::reactive({
      ctrl <- controles_lcg()
      cfg <- lcg_cfg()
      gerar_congruencial(ctrl$n_sim, semente = ctrl$semente, a = cfg$a, c_inc = cfg$c_inc, m = cfg$m)
    })

    sim_inv <- shiny::reactive({
      u <- seq_u()$u
      transformar_inversa(u, chave = input$modelo, param = param_atual())
    })

    output$vb_distintos <- shiny::renderText({
      s <- seq_u()
      sprintf("%s / %s", formatar_inteiro(s$distintos), formatar_inteiro(length(s$u)))
    })

    output$vb_distintos_sub <- shiny::renderText({
      cfg <- lcg_cfg()
      sprintf("m = %s", formatar_inteiro(cfg$m))
    })

    output$vb_media <- shiny::renderText({
      inv <- sim_inv()
      sprintf("%s vs. %s", fmt_num(mean(inv$x), 3), fmt_num(inv$media_teo, 3))
    })

    output$vb_media_sub <- shiny::renderText({
      inv <- sim_inv()
      sprintf("|x̄ − E(X)| = %s", fmt_num(abs(mean(inv$x) - inv$media_teo), 3))
    })

    output$vb_formula <- shiny::renderText(mod_cfg()$formula)
    output$vb_fonte_curta <- shiny::renderText(mod_cfg()$fonte)

    output$grafico_pares <- shiny::renderPlot({
      u <- seq_u()$u
      df_pares <- data.frame(uk = u[-length(u)], uk1 = u[-1])

      ggplot2::ggplot(df_pares, ggplot2::aes(x = uk, y = uk1)) +
        ggplot2::geom_point(colour = paleta_modo(modo())$destaque, alpha = 0.65, size = 1.8) +
        ggplot2::scale_x_continuous(limits = c(0, 1), labels = rotulos_eixo()) +
        ggplot2::scale_y_continuous(limits = c(0, 1), labels = rotulos_eixo()) +
        ggplot2::coord_fixed(ratio = 1) +
        tema_grafico(modo()) +
        ggplot2::labs(
          title = tr("Pares consecutivos", "Consecutive pairs"),
          subtitle = tr(
            "Bom gerador: sem faixas em [0, 1)²",
            "Good generator: no stripes on [0, 1)²"
          ),
          x = expression(u[k]),
          y = expression(u[k + 1]),
          caption = tr(
            "Morettin e Bussab, 9.1; Marsaglia (1968)",
            "Morettin and Bussab, 9.1; Marsaglia (1968)"
          )
        )
    }, alt = shiny::reactive(tr(
      "Gráfico de dispersão dos pares consecutivos u_k e u_{k+1} gerados no quadrado unitário",
      "Scatter plot of consecutive pairs u_k and u_{k+1} generated in the unit square"
    )), bg = "transparent")

    output$grafico_fda <- shiny::renderPlot({
      u <- seq_u()$u
      inv <- sim_inv()
      p <- paleta_modo(modo())
      n_setas <- min(14L, length(u))
      df_proj <- data.frame(u = u[seq_len(n_setas)], x = inv$x[seq_len(n_setas)])

      g <- ggplot2::ggplot() +
        ggplot2::geom_segment(
          data = df_proj,
          ggplot2::aes(x = 0, xend = x, y = u, yend = u),
          colour = p$secundario, linetype = "dotted", linewidth = 0.55
        ) +
        ggplot2::geom_segment(
          data = df_proj,
          ggplot2::aes(x = x, xend = x, y = u, yend = 0),
          colour = paleta_modo(modo())$referencia, alpha = 0.55, linewidth = 0.6
        )

      if (inv$discreta) {
        cf <- inv$curva_fda
        cf_deg <- data.frame(
          x_ini = cf$x[-nrow(cf)],
          x_fim = cf$x[-1],
          fda = cf$fda[-nrow(cf)]
        )
        g <- g +
          ggplot2::geom_segment(
            data = cf_deg,
            ggplot2::aes(x = x_ini, xend = x_fim, y = fda, yend = fda),
            colour = paleta_modo(modo())$destaque, linewidth = 1.15
          ) +
          ggplot2::geom_point(
            data = cf,
            ggplot2::aes(x = x, y = fda),
            colour = paleta_modo(modo())$destaque, size = 2.4
          )
      } else {
        g <- g +
          ggplot2::geom_line(
            data = inv$curva_fda,
            ggplot2::aes(x = x, y = fda),
            colour = paleta_modo(modo())$destaque, linewidth = 1.15
          )
      }

      g +
        ggplot2::geom_point(
          data = df_proj,
          ggplot2::aes(x = x, y = 0),
          colour = paleta_modo(modo())$referencia, size = 2.3
        ) +
        ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
        ggplot2::scale_y_continuous(limits = c(0, 1), labels = rotulos_eixo()) +
        tema_grafico(modo()) +
        ggplot2::labs(
          title = tr("Transformação inversa F(x)", "Inverse transform F(x)"),
          subtitle = sprintf(
            com_cores(tr(
              "{Destaque_f}: acumulada F(x) | {Referencia}: %d sorteios de u",
              "{Destaque}: CDF F(x) | {Referencia}: %d uniform draws"
            ), modo()),
            n_setas
          ),
          x = "x",
          y = "u = F(x)",
          caption = tr(
            "Morettin e Bussab, 9.2–9.5; Casella e Berger, 2.1 e 5.6",
            "Morettin and Bussab, 9.2–9.5; Casella and Berger, 2.1 and 5.6"
          )
        )
    }, alt = shiny::reactive(tr(
      "Curva da função de distribuição acumulada F(x) com setas projetando valores uniformes u sobre o eixo x",
      "Cumulative distribution function F(x) with arrows projecting uniform draws u onto the x axis"
    )))

    output$grafico_amostra <- shiny::renderPlot({
      inv <- sim_inv()
      p <- paleta_modo(modo())

      if (inv$discreta) {
        ks <- inv$curva_mod$x
        tab <- tabulate(inv$x + 1L, nbins = max(ks) + 1L)
        freq_emp <- tab[ks + 1L] / length(inv$x)
        df_bar <- data.frame(
          x = rep(ks, 2L),
          prob = c(freq_emp, inv$curva_mod$y),
          tipo = factor(
            c(rep(tr("Simulada", "Simulated"), length(ks)), rep(tr("Teórica", "Theoretical"), length(ks))),
            levels = c(tr("Simulada", "Simulated"), tr("Teórica", "Theoretical"))
          )
        )
        ggplot2::ggplot(df_bar, ggplot2::aes(x = factor(x), y = prob, fill = tipo)) +
          ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.72), width = 0.65) +
          ggplot2::scale_fill_manual(values = c(paleta_modo(modo())$destaque, paleta_modo(modo())$referencia)) +
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          tema_grafico(modo()) +
          ggplot2::theme(legend.position = "top") +
          ggplot2::labs(
            title = tr("Amostra vs. modelo discreto", "Sample vs. discrete model"),
            subtitle = sprintf("n = %s", formatar_inteiro(length(inv$x))),
            x = "x", y = tr("Probabilidade / frequência", "Probability / frequency"),
            fill = NULL,
            caption = tr(
              "Morettin e Bussab, 9.2 e 9.5; Casella e Berger, 5.6.1",
              "Morettin and Bussab, 9.2 and 9.5; Casella and Berger, 5.6.1"
            )
          )
      } else {
        df_x <- data.frame(x = inv$x)
        ggplot2::ggplot(df_x, ggplot2::aes(x = x)) +
          ggplot2::geom_histogram(
            ggplot2::aes(y = ggplot2::after_stat(density)),
            bins = 24, fill = paleta_modo(modo())$destaque, alpha = 0.35, colour = p$fundo
          ) +
          ggplot2::geom_line(
            data = inv$curva_mod,
            ggplot2::aes(x = x, y = y),
            colour = paleta_modo(modo())$referencia, linewidth = 1.1
          ) +
          ggplot2::scale_x_continuous(labels = rotulos_eixo()) +
          ggplot2::scale_y_continuous(labels = rotulos_eixo()) +
          tema_grafico(modo()) +
          ggplot2::labs(
            title = tr("Amostra vs. densidade f(x)", "Sample vs. density f(x)"),
            subtitle = sprintf(
              com_cores(tr("n = %s | Curva {referencia_f}: densidade exata", "n = %s | {Referencia} curve: exact density"), modo()),
              formatar_inteiro(length(inv$x))
            ),
            x = "x", y = tr("Densidade", "Density"),
            caption = tr(
              "Morettin e Bussab, 7.4.3 e Ex. 9.10; Casella e Berger, Ex. 5.6.3",
              "Morettin and Bussab, 7.4.3 and Ex. 9.10; Casella and Berger, Ex. 5.6.3"
            )
          )
      }
    }, alt = shiny::reactive(tr(
      "Comparação entre a distribuição empírica simulada pela transformação inversa e o modelo teórico exato",
      "Comparison between the empirical distribution simulated via the inverse transform and the exact theoretical model"
    )))

    output$tabela_momentos <- shiny::renderUI({
      u <- seq_u()$u
      inv <- sim_inv()
      x <- inv$x
      df <- data.frame(
        Medida = c(
          tr("Uniforme: média de u", "Uniform: mean of u"),
          tr("Uniforme: variância amostral s²(u)", "Uniform: sample variance s²(u)"),
          tr("Alvo X: média", "Target X: mean"),
          tr("Alvo X: variância (s² com n − 1)", "Target X: variance (s² with n − 1)"),
          tr("Alvo X: desvio padrão", "Target X: standard deviation")
        ),
        Teorico = c(
          fmt_num(0.5, 4),
          fmt_num(1 / 12, 4),
          fmt_num(inv$media_teo, 4),
          fmt_num(inv$var_teo, 4),
          fmt_num(sqrt(inv$var_teo), 4)
        ),
        Simulado = c(
          fmt_num(mean(u), 4),
          fmt_num(stats::var(u), 4),
          fmt_num(mean(x), 4),
          fmt_num(stats::var(x), 4),
          fmt_num(stats::sd(x), 4)
        ),
        stringsAsFactors = FALSE
      )
      names(df) <- c(tr("Quantidade", "Quantity"), tr("Teórico", "Theoretical"), tr("Simulado", "Simulated"))
      tabela_html(df, c("", "num", "num"))
    })

    output$leitura_momentos <- shiny::renderUI({
      s <- seq_u()
      inv <- sim_inv()
      if (s$distintos < min(30L, length(s$u))) {
        return(shiny::p(class = "mb-0", tr(
          "Como o módulo m do gerador é pequeno, os mesmos valores de u se repetem dezenas de vezes: aumentar n apenas repete o ciclo sem aproximar a distribuição teórica.",
          "Because the generator modulus m is small, the exact same u values repeat over and over: raising n merely replays the cycle without approaching the theoretical distribution."
        )))
      }
      shiny::p(class = "mb-0", sprintf(
        tr(
          "Com %s pontos gerados, a média simulada difere de E(X) por %s e o desvio padrão difere de √Var(X) por %s.",
          "With %s generated points, the simulated mean differs from E(X) by %s and the standard deviation differs from √Var(X) by %s."
        ),
        formatar_inteiro(length(inv$x)),
        fmt_num(abs(mean(inv$x) - inv$media_teo), 3),
        fmt_num(abs(stats::sd(inv$x) - sqrt(inv$var_teo)), 3)
      ))
    })
  })
}
