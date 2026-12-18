# =============================================================================
# Script:  dados.R (cálculos puros e exemplos dos livros de Regressão linear simples)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-17
#
# Entrada:
#   - Parâmetros e escolhas fornecidos pelos módulos de interface
# Saída:
#   - Presets verificados (Morettin e Bussab Cap. 16, Agresti e Finlay Caps. 9 e 14,
#     Casella e Berger Caps. 11 e 12, Wooldridge Caps. 2 e 8, Angrist e Pischke
#     Caps. 3 e 8), funções puras de MQO, inferência, bandas simultâneas (Bonferroni
#     e Scheffé), diagnóstico de resíduos, retas resistentes/robustas (três grupos,
#     LAD e M-estimador de Huber), erros-padrão robustos (HC0–HC3), testes de
#     Breusch-Pagan e White, viés de variável omitida (OVB), atenuação por erro de
#     medida (EIV) e textos bilíngues
# =============================================================================

cartao_cuidados <- function(titulo, itens) {
  bslib::card(
    bslib::card_header(titulo),
    bslib::card_body(
      shiny::tags$ul(
        class = "mb-0",
        purrr::imap(itens, \(texto, nome) shiny::tags$li(shiny::strong(paste0(nome, ": ")), texto))
      )
    )
  )
}

referencia_capitulo <- function(autores, ano, titulo_cap, editores, titulo_livro, paginas, editora) {
  esc <- htmltools::htmlEscape
  em_txt <- tr("Em ", "In ")
  eds_txt <- tr("(Orgs.)", "(Eds.)")
  shiny::tags$li(shiny::HTML(paste0(
    esc(autores), " (", ano, "). ", esc(titulo_cap), ". ",
    em_txt, esc(editores), " ", eds_txt, ", <em>", esc(titulo_livro), "</em> (pp. ",
    esc(paginas), "). ", esc(editora), "."
  )))
}

limpar_zero <- function(x, tol = 1e-12) {
  ifelse(abs(x) < tol, 0, x)
}

fmt_ic <- function(inf, sup, digitos = 2) {
  sep <- tr("; ", ", ")
  paste0("[", fmt_num(inf, digitos), sep, fmt_num(sup, digitos), "]")
}

# Evita "valor-p = < 0,0001" quando fmt_p_app() devolve "< 0,0001"
sprintf_p <- function(...) {
  gsub("= <", "<", sprintf(...), fixed = TRUE)
}

fmt_p_app <- function(p) {
  purrr::map_chr(p, \(val) {
    if (!is.finite(val)) return("—")
    if (val < 0.0001) tr("< 0,0001", "< 0.0001") else fmt_num(val, 4)
  })
}

fmt_eq_reta <- function(a, b, var_x = "x", var_y = "ŷ", dig_a = 2, dig_b = 2) {
  sinal <- if (b >= 0) "+" else "−"
  sprintf("%s = %s %s %s·%s", var_y, fmt_num(a, dig_a), sinal, fmt_num(abs(b), dig_b), var_x)
}

# Conjuntos de dados verificados dos livros para a Aba 1 (MQO e R²)
presets_mqo <- function() {
  # 1. Morettin e Bussab, Exs. 16.1–16.7 e 16.11 (Tabela 16.1, p. 455, n = 20)
  df_mb161 <- data.frame(
    x = rep(c(20, 25, 30, 35, 40), each = 4L),
    y = c(96, 92, 106, 100, 98, 104, 110, 101, 116, 106, 109, 100, 112, 105, 118, 108, 113, 112, 127, 117),
    stringsAsFactors = FALSE
  )

  # 2. Morettin e Bussab, Ex. 16.8 (Tabela 16.5, p. 471; Draper e Smith, 1998, n = 25)
  df_mb168 <- data.frame(
    x = c(35.3, 29.7, 30.8, 58.8, 61.4, 71.3, 74.4, 76.7, 70.7, 57.5, 46.4, 28.9, 28.1, 39.1, 46.8, 48.5, 59.3, 70.0, 70.0, 74.5, 72.1, 58.1, 44.6, 33.4, 28.6),
    y = c(10.98, 11.13, 12.51, 8.40, 9.27, 8.73, 6.36, 8.50, 7.82, 9.14, 8.24, 12.19, 11.88, 9.57, 10.94, 9.58, 10.09, 8.11, 6.83, 8.88, 7.68, 8.47, 8.86, 10.36, 11.08),
    stringsAsFactors = FALSE
  )

  # 3. Casella e Berger, Exs. 11.3.1 e 11.3.4 (safra de uvas, n = 12)
  df_cbuvas <- data.frame(
    x = c(116.37, 82.77, 110.68, 97.50, 115.88, 80.19, 125.24, 116.15, 117.36, 93.31, 107.46, 122.30),
    y = c(5.6, 3.2, 4.5, 4.2, 5.2, 2.7, 4.8, 4.9, 4.7, 4.1, 4.4, 5.4),
    stringsAsFactors = FALSE
  )

  # 4. Casella e Berger, Tabela 11.3.1 (seção 11.3.1, Fig. 11.3.1, n = 24)
  df_cbtab <- data.frame(
    x = c(3.74, 3.66, 0.78, 2.40, 2.18, 1.93, 0.20, 2.50, 3.50, 1.35, 2.36, 3.13, 1.22, 1.00, 1.29, 0.95, 1.05, 2.92, 1.76, 0.51, 2.17, 1.99, 1.53, 2.60),
    y = c(3.22, 4.87, 0.12, 2.31, 4.25, 2.24, 2.81, 3.71, 3.11, 0.90, 4.39, 4.36, 1.23, 3.13, 4.05, 2.28, 3.60, 5.39, 4.12, 3.16, 4.40, 1.18, 2.54, 4.89),
    stringsAsFactors = FALSE
  )

  # 5. Agresti e Finlay, Exs. 14.6, 14.7 e 14.9 (Tabela 14.6, p. 464, n = 39 nações; PIB em US$ 10 mil)
  df_af146 <- data.frame(
    x = c(
      2090, 3524, 26275, 31289, 29096, 2788, 27079, 4591, 1100, 39332, 1220, 31058, 29410,
      29115, 15608, 564, 2066, 38487, 16481, 33713, 4187, 6121, 31532, 19847, 428, 48412,
      555, 989, 3018, 3489, 9532, 20404, 33676, 43553, 3399, 30253, 37648, 482, 565
    ) / 10000,
    y = c(
      2.5, 2.4, 1.7, 1.4, 1.7, 2.3, 1.5, 2.0, 1.7, 1.8, 3.3, 1.7, 1.9,
      1.3, 1.3, 3.1, 2.1, 1.9, 2.9, 1.3, 2.9, 2.4, 1.7, 2.0, 5.8, 1.8,
      4.3, 3.2, 1.3, 2.8, 4.1, 1.3, 1.6, 1.4, 2.5, 1.7, 2.0, 2.3, 6.2
    ),
    stringsAsFactors = FALSE
  )

  # 6. Morettin e Bussab, Problema 16.23 (p. 487; Galton, 1886, ervilhas, n = 7)
  df_galton <- data.frame(
    x = c(15, 16, 17, 18, 19, 20, 21),
    y = c(15.4, 15.7, 16.0, 16.3, 16.6, 17.0, 17.3),
    stringsAsFactors = FALSE
  )

  # 7. Morettin e Bussab, Ex. 16.9 (p. 474, substância no sangue, reta pela origem, n = 9)
  df_mb169 <- data.frame(
    x = c(119, 155, 174, 190, 196, 233, 272, 253, 276),
    y = c(112, 152, 172, 183, 192, 228, 263, 239, 263),
    stringsAsFactors = FALSE
  )

  list(
    mb_16_1_reacao = list(
      rotulo = tr(
        "Morettin e Bussab, Exs. 16.1–16.6: tempo de reação × idade (n = 20)",
        "Morettin & Bussab, Exs. 16.1–16.6: reaction time × age (n = 20)"
      ),
      curto = tr("Exs. 16.1–16.6 de Morettin e Bussab (reação × idade, n = 20)", "Morettin & Bussab Exs. 16.1–16.6 (reaction × age, n = 20)"),
      simulado = FALSE,
      digitos = 2L,
      z_padrao = 28,
      eixo_x = tr("Idade X (anos)", "Age X (years)"),
      eixo_y = tr("Tempo de reação Y", "Reaction time Y"),
      df = df_mb161,
      nota = tr(
        paste(
          "Tabela 16.1 (p. 455) e Tabela 16.3 (p. 458): os mesmos n = 20 indivíduos do Ex. 15.1 da ANOVA.",
          "Ajuste: ŷ = 80,50 + 0,90·x (eq. 16.18), SQReg = 810,00 (gl = 1), SQRes = 563,00 (gl = 18, Sₑ = 5,59),",
          "SQTot = 1.373,00 (S = 8,50), R² = 59,0% e F = 25,90 (t = 5,09). Em relação às cinco médias livres da ANOVA",
          "(SQEntre = 819,00 em 4 gl), restringir as médias a uma reta consome apenas 9,00 de soma de quadrados em 3 gl."
        ),
        paste(
          "Table 16.1 (p. 455) and Table 16.3 (p. 458): the same n = 20 subjects from ANOVA Ex. 15.1.",
          "Fit: ŷ = 80.50 + 0.90·x (eq. 16.18), SSReg = 810.00 (df = 1), SSRes = 563.00 (df = 18, Sₑ = 5.59),",
          "SSTot = 1,373.00 (S = 8.50), R² = 59.0% and F = 25.90 (t = 5.09). Compared with the five unrestricted ANOVA",
          "group means (SSBetween = 819.00 on 4 df), constraining the means to a line loses only 9.00 in sum of squares across 3 df."
        )
      )
    ),
    mb_16_8_vapor = list(
      rotulo = tr(
        "Morettin e Bussab, Ex. 16.8: vapor × temperatura (Draper e Smith, n = 25)",
        "Morettin & Bussab, Ex. 16.8: steam × temperature (Draper & Smith, n = 25)"
      ),
      curto = tr("Ex. 16.8 de Morettin e Bussab (vapor × temperatura, n = 25)", "Morettin & Bussab Ex. 16.8 (steam × temperature, n = 25)"),
      simulado = FALSE,
      digitos = 3L,
      z_padrao = 55,
      eixo_x = tr("Temperatura média X (°F)", "Mean temperature X (°F)"),
      eixo_y = tr("Quantidade de vapor Y", "Steam amount Y"),
      df = df_mb168,
      nota = tr(
        paste(
          "Tabela 16.5 (p. 471; Draper e Smith, 1998, Apêndice A): processo industrial com x̄ = 52,60 °F e ȳ = 9,424.",
          "A reta centrada ŷ = 9,424 − 0,0798·(x − 52,6) (eq. 16.63) equivale a ŷ = 13,623 − 0,0798·x (eq. 16.64),",
          "com R² = 71,44% e associação linear negativa entre temperatura externa e consumo de vapor."
        ),
        paste(
          "Table 16.5 (p. 471; Draper & Smith, 1998, Appendix A): industrial process with x̄ = 52.60 °F and ȳ = 9.424.",
          "The centered line ŷ = 9.424 − 0.0798·(x − 52.6) (eq. 16.63) equals ŷ = 13.623 − 0.0798·x (eq. 16.64),",
          "with R² = 71.44% and a negative linear association between outdoor temperature and steam usage."
        )
      )
    ),
    cb_11_3_uvas = list(
      rotulo = tr(
        "Casella e Berger, Exs. 11.3.1 e 11.3.4: safra de uvas × cachos (n = 12)",
        "Casella & Berger, Exs. 11.3.1 & 11.3.4: grape crop × cluster count (n = 12)"
      ),
      curto = tr("Exs. 11.3.1 e 11.3.4 de Casella e Berger (uvas, n = 12)", "Casella & Berger Exs. 11.3.1 & 11.3.4 (grapes, n = 12)"),
      simulado = FALSE,
      digitos = 3L,
      z_padrao = 100,
      eixo_x = tr("Contagem de cachos em julho X", "July cluster count X"),
      eixo_y = tr("Produção de uvas Y (t/acre)", "Grape yield Y (tons/acre)"),
      df = df_cbuvas,
      nota = tr(
        paste(
          "Seções 11.3 e 11.3.4: previsão da safra (toneladas por acre) pela contagem de cachos em julho (1971–1983,",
          "sem 1972). Ajuste: ŷ = −1,028 + 0,0514·x, SQReg = 6,66 (gl = 1), SQRes = 1,33 (gl = 10, QMRes = 0,133),",
          "F = 50,23 e R² = 83,40%."
        ),
        paste(
          "Sections 11.3 and 11.3.4: predicting grape yield (tons per acre) from July cluster counts (1971–1983,",
          "excluding 1972). Fit: ŷ = −1.028 + 0.0514·x, Reg SS = 6.66 (df = 1), RSS = 1.33 (df = 10, MS = 0.133),",
          "F = 50.23 and R² = 83.40%."
        )
      )
    ),
    cb_11_3_tab = list(
      rotulo = tr(
        "Casella e Berger, Tabela 11.3.1: regressão de Y em X vs. X em Y (n = 24)",
        "Casella & Berger, Table 11.3.1: Y-on-X vs. X-on-Y regression (n = 24)"
      ),
      curto = tr("Tabela 11.3.1 de Casella e Berger (n = 24)", "Casella & Berger Table 11.3.1 (n = 24)"),
      simulado = FALSE,
      digitos = 2L,
      z_padrao = 3.0,
      eixo_x = "X",
      eixo_y = "Y",
      df = df_cbtab,
      nota = tr(
        paste(
          "Seção 11.3.1 (Fig. 11.3.1 e Fig. 12.2.2): x̄ = 1,95, ȳ = 3,18, Sₓₓ = 22,82, Sᵧᵧ = 43,62 e Sₓᵧ = 15,48.",
          "Minimizar resíduos verticais (Y em X) dá ŷ = 1,86 + 0,68·x; minimizar distâncias horizontais (X em Y) dá",
          "ŷ = −2,31 + 2,82·x. O produto das inclinações é b·b' = r² = 0,2408 ≤ 1 (desigualdade de Cauchy-Schwarz)."
        ),
        paste(
          "Section 11.3.1 (Fig. 11.3.1 and Fig. 12.2.2): x̄ = 1.95, ȳ = 3.18, Sₓₓ = 22.82, Sᵧᵧ = 43.62 and Sₓᵧ = 15.48.",
          "Minimizing vertical residuals (Y on X) yields ŷ = 1.86 + 0.68·x; minimizing horizontal distances (X on Y)",
          "yields ŷ = −2.31 + 2.82·x. The slope product is b·b' = r² = 0.2408 ≤ 1 (Cauchy-Schwarz inequality)."
        )
      )
    ),
    af_14_6_fecund = list(
      rotulo = tr(
        "Agresti e Finlay, Ex. 14.6: fecundidade × PIB per capita (n = 39 nações)",
        "Agresti & Finlay, Ex. 14.6: fertility × GDP per capita (n = 39 nations)"
      ),
      curto = tr("Ex. 14.6 de Agresti e Finlay (fecundidade × PIB, n = 39)", "Agresti & Finlay Ex. 14.6 (fertility × GDP, n = 39)"),
      simulado = FALSE,
      digitos = 3L,
      z_padrao = 2.5,
      eixo_x = tr("PIB per capita X (US$ 10 mil)", "GDP per capita X (US$ 10,000s)"),
      eixo_y = tr("Taxa de fecundidade Y (filhos/mulher)", "Fertility rate Y (births/woman)"),
      df = df_af146,
      nota = tr(
        paste(
          "Tabela 14.6 (p. 464, Relatório de Desenvolvimento Humano da ONU): PIB em dezenas de milhares de dólares.",
          "A reta ŷ = 3,042 − 0,415·x tem r = −0,564 e R² = 31,8%, mas extrapola fecundidade negativa acima de",
          "US$ 73,2 mil e ignora a curvatura convexa examinada na Aba 3."
        ),
        paste(
          "Table 14.6 (p. 464, UN Human Development Report): GDP measured in tens of thousands of US dollars.",
          "The line ŷ = 3.042 − 0.415·x yields r = −0.564 and R² = 31.8%, yet extrapolates negative fertility above",
          "US$ 73.2 thousand and misses the convex curvature examined in Tab 3."
        )
      )
    ),
    mb_p23_galton = list(
      rotulo = tr(
        "Morettin e Bussab, Prob. 16.23: ervilhas de Galton — regressão à média (n = 7)",
        "Morettin & Bussab, Prob. 16.23: Galton's sweet peas — regression to the mean (n = 7)"
      ),
      curto = tr("Prob. 16.23 de Morettin e Bussab (ervilhas de Galton, n = 7)", "Morettin & Bussab Prob. 16.23 (Galton's peas, n = 7)"),
      simulado = FALSE,
      digitos = 3L,
      z_padrao = 20,
      eixo_x = tr("Diâmetro das sementes-pais X (0,01 pol.)", "Parent seed diameter X (0.01 in.)"),
      eixo_y = tr("Diâmetro médio das filhas Y (0,01 pol.)", "Offspring mean diameter Y (0.01 in.)"),
      df = df_galton,
      nota = tr(
        paste(
          "Páginas 486–487 (experimento clássico de Galton, 1886): ŷ = 10,607 + 0,318·x (R² = 99,81%).",
          "Como a inclinação 0,318 fica bem abaixo de 1, sementes-pais maiores que a média geram descendentes acima da",
          "média, porém mais próximos do centro — fenômeno que Galton batizou de regressão à mediocridade (média)."
        ),
        paste(
          "Pages 486–487 (classic experiment from Galton, 1886): ŷ = 10.607 + 0.318·x (R² = 99.81%).",
          "Because the slope 0.318 lies well below 1, above-average parent seeds produce above-average offspring that",
          "revert closer to the center — the phenomenon Galton named regression towards mediocrity (the mean)."
        )
      )
    ),
    mb_16_9_sangue = list(
      rotulo = tr(
        "Morettin e Bussab, Ex. 16.9: dosagem sanguínea — reta pela origem (n = 9)",
        "Morettin & Bussab, Ex. 16.9: blood assay — line through the origin (n = 9)"
      ),
      curto = tr("Ex. 16.9 de Morettin e Bussab (sangue, n = 9)", "Morettin & Bussab Ex. 16.9 (blood assay, n = 9)"),
      simulado = FALSE,
      digitos = 3L,
      z_padrao = 210,
      eixo_x = tr("Método rápido X", "Fast assay X"),
      eixo_y = tr("Análise química exata Y", "Exact chemical analysis Y"),
      df = df_mb169,
      nota = tr(
        paste(
          "Seção 16.6.1 (p. 474): comparação de método laboratorial rápido (X) com análise exata (Y).",
          "Com intercepto, os dados dão ŷ = 3,558 + 0,949·x (IC 95% do intercepto [−7,55; 14,67] inclui zero). Pela origem",
          "(selecione na comparação), β̃ = Σxᵢyᵢ / Σxᵢ² = 396.933 / 411.436 = 0,9648; nos dados e somas impressos,",
          "Σ(yᵢ − β̃xᵢ)² / 8 = 10,8467 (Sₑ = 3,2934, t = 187,90), de modo que o Sₑ² = 5,9136 impresso na p. 474 não se reproduz."
        ),
        paste(
          "Section 16.6.1 (p. 474): comparing a rapid blood assay (X) against an exact chemical analysis (Y).",
          "With an intercept, the data give ŷ = 3.558 + 0.949·x (95% intercept CI [−7.55, 14.67] includes zero). Through the origin",
          "(select under comparison), β̃ = Σxᵢyᵢ / Σxᵢ² = 396,933 / 411,436 = 0.9648; from the printed data and sums,",
          "Σ(yᵢ − β̃xᵢ)² / 8 = 10.8467 (Sₑ = 3.2934, t = 187.90), so the printed Sₑ² = 5.9136 on p. 474 does not reproduce."
        )
      )
    ),
    sim_linear = list(
      rotulo = tr(
        "Simulação linear normal (parâmetros ajustáveis, sorteio fixo)",
        "Normal linear simulation (adjustable parameters, fixed draw)"
      ),
      curto = tr("Simulação linear normal", "Normal linear simulation"),
      simulado = TRUE,
      digitos = 2L,
      z_padrao = 6.0,
      eixo_x = "X",
      eixo_y = "Y",
      df = NULL,
      nota = tr(
        paste(
          "Amostra gerada a partir de Yᵢ = β₀ + β₁Xᵢ + eᵢ com Xᵢ em [1; 10] e eᵢ ~ N(0, σₑ²).",
          "Alterar n, β₀, β₁ ou σₑ transforma a mesma base padronizada, isolando o efeito matemático de cada parâmetro."
        ),
        paste(
          "Sample generated from Yᵢ = β₀ + β₁Xᵢ + eᵢ with Xᵢ in [1, 10] and eᵢ ~ N(0, σₑ²).",
          "Changing n, β₀, β₁ or σₑ transforms the same standardized draw, isolating each parameter's mathematical effect."
        )
      )
    )
  )
}

presets_inferencia <- function() {
  # Morettin e Bussab, Problema 16.25 (p. 488, resposta p. 535, n = 20): calibração H0: beta1 = 1
  df_p25 <- data.frame(
    x = c(rep(1, 4L), rep(3, 5L), rep(5, 3L), rep(10, 4L), rep(15, 4L)),
    y = c(
      1.1, 0.7, 1.8, 0.4,
      3.0, 1.4, 4.9, 4.4, 4.5,
      7.3, 8.2, 6.2,
      12.0, 13.1, 12.6, 13.2,
      18.7, 19.7, 17.4, 17.1
    ),
    stringsAsFactors = FALSE
  )

  pr_mqo <- presets_mqo()

  list(
    aba1 = list(
      rotulo = tr("Dados ativos da Aba 1 (sincronizado)", "Active data from Tab 1 (synchronized)"),
      curto = tr("Dados ativos da Aba 1", "Active data from Tab 1"),
      simulado = FALSE,
      usa_aba1 = TRUE,
      alpha = 0.05,
      beta0_h0 = 0,
      z_padrao = 28,
      digitos = 2L,
      eixo_x = "X",
      eixo_y = "Y",
      df = NULL,
      nota = tr(
        paste(
          "Reaproveita o conjunto selecionado na Aba 1. No padrão inicial (Morettin e Bussab, Exs. 16.4–16.6, pp. 464–467),",
          "confira z = 28 anos: ŷ(28) = 105,70, IC 95% de μ(28) = [102,97; 108,43] (105,7 ± 2,7 no Ex. 16.6; ]102,98; 108,43[",
          "no Prob. 16.37) e IP 95% = [93,64; 117,76]. Nota sobre o Ex. 16.4 (p. 464): 2,1009 × 5,5927 / √1.000 = 0,3716 dá",
          "IC 95%(β) = [0,53; 1,27], e não o [0,60; 1,20] (margem 0,30) impresso no livro."
        ),
        paste(
          "Reuses the dataset active in Tab 1. Under the initial preset (Morettin & Bussab, Exs. 16.4–16.6, pp. 464–467),",
          "check z = 28 years: ŷ(28) = 105.70, 95% CI for μ(28) = [102.97, 108.43] (105.7 ± 2.7 in Ex. 16.6; ]102.98, 108.43[",
          "in Prob. 16.37) and 95% PI = [93.64, 117.76]. Note on Ex. 16.4 (p. 464): 2.1009 × 5.5927 / √1,000 = 0.3716 yields",
          "95% CI(β) = [0.53, 1.27], rather than the [0.60, 1.20] (margin 0.30) printed in the book."
        )
      )
    ),
    mb_p25_calibracao = list(
      rotulo = tr(
        "Morettin e Bussab, Prob. 16.25: calibração de ácido lático (H₀: β = 1, n = 20)",
        "Morettin & Bussab, Prob. 16.25: lactic acid calibration (H₀: β = 1, n = 20)"
      ),
      curto = tr("Prob. 16.25 de Morettin e Bussab (calibração, n = 20)", "Morettin & Bussab Prob. 16.25 (calibration, n = 20)"),
      simulado = FALSE,
      usa_aba1 = FALSE,
      alpha = 0.05,
      beta0_h0 = 1,
      z_padrao = 8,
      digitos = 3L,
      eixo_x = tr("Concentração conhecida X", "Known concentration X"),
      eixo_y = tr("Concentração registrada Y", "Recorded concentration Y"),
      df = df_p25,
      nota = tr(
        paste(
          "Página 488 (resposta na p. 535): um aparelho bem calibrado exige α = 0 e β = 1. A tabela de ANOVA só testa",
          "H₀: β = 0 (F = 681,55), mas o teste t geral H₀: β = 1 dá t = (1,228 − 1) / 0,0470 = 4,84 (> 2,101; o livro",
          "imprime 4,85 com arredondamento intermediário), revelando viés multiplicativo do instrumento."
        ),
        paste(
          "Page 488 (answer on p. 535): a properly calibrated instrument requires α = 0 and β = 1. The ANOVA F table only",
          "tests H₀: β = 0 (F = 681.55), whereas the general t test H₀: β = 1 gives t = (1.228 − 1) / 0.0470 = 4.84 (> 2.101;",
          "the book prints 4.85 from intermediate rounding), detecting multiplicative calibration bias."
        )
      )
    ),
    cb_11_3_bandas = list(
      rotulo = tr(
        "Casella e Berger, Fig. 11.3.3: banda de Scheffé vs. Bonferroni (n = 24, α = 10%)",
        "Casella & Berger, Fig. 11.3.3: Scheffé band vs. Bonferroni (n = 24, α = 10%)"
      ),
      curto = tr("Fig. 11.3.3 de Casella e Berger (Tabela 11.3.1, n = 24)", "Casella & Berger Fig. 11.3.3 (Table 11.3.1, n = 24)"),
      simulado = FALSE,
      usa_aba1 = FALSE,
      alpha = 0.10,
      beta0_h0 = 0,
      m_bonf = 2L,
      z_padrao = 3.5,
      digitos = 2L,
      eixo_x = "X",
      eixo_y = "Y",
      df = pr_mqo$cb_11_3_tab$df,
      nota = tr(
        paste(
          "Seção 11.3.6 (Teo. 11.3.6 e Fig. 11.3.3): dados da Tabela 11.3.1 com α = 0,10 (confiança de 90%).",
          "A banda de Scheffé usa M_α = √(2·F₂,₂₂;₀,₁₀) = 2,263 para cobrir a reta inteira. Na figura, Bonferroni cobre m = 2",
          "pontos (x = 1 e x = 3), com t₂₂;α/4 = 2,074 < M_α. Suba m para 3: t₂₂;α/6 = 2,270 já supera M_α, e a banda da reta",
          "inteira fica mais estreita que Bonferroni, o caso que o livro descreve sem ocorrer na figura."
        ),
        paste(
          "Section 11.3.6 (Thm. 11.3.6 and Fig. 11.3.3): Table 11.3.1 data at α = 0.10 (90% confidence).",
          "Scheffé's band uses M_α = √(2·F₂,₂₂;₀.₁₀) = 2.263 to cover the entire line. In the figure, Bonferroni covers m = 2",
          "points (x = 1 and x = 3), with t₂₂;α/4 = 2.074 < M_α. Raise m to 3: t₂₂;α/6 = 2.270 already exceeds M_α, and the",
          "whole-line band becomes narrower than Bonferroni, the case the book describes without it occurring in the figure."
        )
      )
    ),
    sim_inferencia = list(
      rotulo = tr(
        "Simulação normal (variar n e σₑ sobre sorteio fixo)",
        "Normal simulation (vary n and σₑ on a fixed draw)"
      ),
      curto = tr("Simulação normal para inferência", "Normal simulation for inference"),
      simulado = TRUE,
      usa_aba1 = FALSE,
      alpha = 0.05,
      beta0_h0 = 0,
      z_padrao = 6.0,
      digitos = 2L,
      eixo_x = "X",
      eixo_y = "Y",
      df = NULL,
      nota = tr(
        paste(
          "Aumente n mantendo σₑ fixo: a faixa de confiança de E(Y | X = z) encolhe à taxa 1/√n rumo à reta verdadeira,",
          "ao passo que o intervalo de predição estaciona em torno de ±t·σₑ devido ao termo irredutível 1 dentro da raiz."
        ),
        paste(
          "Increase n while holding σₑ fixed: the confidence band for E(Y | X = z) shrinks at rate 1/√n toward the true line,",
          "whereas the prediction band stabilizes near ±t·σₑ because of the irreducible 1 inside the square root."
        )
      )
    )
  )
}

presets_residuos <- function() {
  # Morettin e Bussab, Ex. 16.10 (Tabela 16.6, p. 475, n = 10): inflação no Brasil 1961–1979
  df_inflacao <- data.frame(
    x = seq(-9, 9, by = 2),
    y = c(9, 24, 72, 128, 192, 277, 373, 613, 1236, 2639),
    stringsAsFactors = FALSE
  )

  # Morettin e Bussab, Ex. 16.13 (Tabela 16.8, p. 483; Graedel e Kleiner, 1985, n = 15): vento na Filadélfia
  df_vento <- data.frame(
    x = seq_len(15L),
    y = c(22.2, 61.1, 13.0, 27.8, 22.2, 7.4, 7.4, 7.4, 20.4, 20.4, 20.4, 11.1, 13.0, 7.4, 14.8),
    stringsAsFactors = FALSE
  )

  # Casella e Berger, Exs. 12.4.2 e 12.4.4 (Tabela 12.4.1, n = 23): CO2 x O2 em potoroos
  df_poto_limpo <- data.frame(
    x = c(20, 19.6, 19.6, 19.4, 18.4, 19, 19, 18.3, 18.2, 18.6, 19.2, 18.2, 18.7, 18.5, 18, 17.4, 16.5, 17.2, 17.3, 17.8, 17.3, 18.4, 16.9),
    y = c(1, 1.2, 1.1, 1.4, 2.3, 1.7, 1.7, 2.4, 2.1, 2.1, 1.2, 2.3, 1.9, 2.4, 2.6, 2.9, 4.0, 3.3, 3.0, 3.4, 2.9, 1.9, 3.9),
    stringsAsFactors = FALSE
  )
  sigma_poto_limpo <- summary(stats::lm(y ~ x, data = df_poto_limpo))$sigma
  df_poto_erro <- df_poto_limpo
  df_poto_erro$x[15L] <- 10

  pr_mqo <- presets_mqo()

  list(
    aba1 = list(
      rotulo = tr("Dados ativos da Aba 1 (sincronizado)", "Active data from Tab 1 (synchronized)"),
      curto = tr("Dados ativos da Aba 1", "Active data from Tab 1"),
      simulado = FALSE,
      usa_aba1 = TRUE,
      permite_log_x = TRUE,
      permite_log_y = TRUE,
      forma_padrao = "nivel_nivel",
      sigma_huber = NULL,
      eixo_x = "X",
      eixo_y = "Y",
      df = NULL,
      nota = tr(
        paste(
          "Inspeciona os resíduos do conjunto ativo na Aba 1. No Ex. 16.7 de Morettin e Bussab (Tabela 16.4, p. 468),",
          "os resíduos não violam média zero nem variância comum, mas o livro conclui pelo histograma (Fig. 16.8) e pelo",
          "gráfico Q-Q (Fig. 16.9, p. 470) que eles não são normais; com n = 20, o teste de Shapiro-Wilk não rejeita a",
          "normalidade (p = 0,22). Nota tipográfica: na 8.ª linha da Tabela 16.4 (25 anos, ê₈ = −2,0, ẑ₈ = −0,36),",
          "r̂₈ = −0,37 sai impresso como 0,37 sem o sinal negativo. Na reta resistente do Ex. 16.11 (pp. 480–481), o livro",
          "imprime ỹ = 88,3 + 0,6·x, mas a mediana de Y no grupo D (108, 112, 112, 113, 117, 118, 127) é 113, e não 112:",
          "os pontos-resumo (20; 100), (30; 107,5) e (40; 113) dão ỹ = 87,33 + 0,65·x, a reta traçada aqui. Mesmo com",
          "y_D = 112, a conta daria a₀ = 88,5."
        ),
        paste(
          "Inspects residuals from Tab 1's active dataset. In Morettin & Bussab Ex. 16.7 (Table 16.4, p. 468),",
          "residuals violate neither zero mean nor common variance, but the book concludes from the histogram (Fig. 16.8)",
          "and the Q-Q plot (Fig. 16.9, p. 470) that they are not normal; with n = 20, the Shapiro-Wilk test does not reject",
          "normality (p = 0.22). Typographical note: on row 8 of Table 16.4 (age 25, ê₈ = −2.0, ẑ₈ = −0.36), r̂₈ = −0.37",
          "is printed as 0.37 without its minus sign. For the resistant line in Ex. 16.11 (pp. 480–481), the book prints",
          "ỹ = 88.3 + 0.6·x, but the median of Y in group D (108, 112, 112, 113, 117, 118, 127) is 113, not 112: the",
          "summary points (20, 100), (30, 107.5) and (40, 113) give ỹ = 87.33 + 0.65·x, the line drawn here. Even with",
          "y_D = 112, the arithmetic would give a₀ = 88.5."
        )
      )
    ),
    mb_16_10_inflacao = list(
      rotulo = tr(
        "Morettin e Bussab, Ex. 16.10: inflação no Brasil 1961–1979 (exponencial, n = 10)",
        "Morettin & Bussab, Ex. 16.10: Brazilian inflation 1961–1979 (exponential, n = 10)"
      ),
      curto = tr("Ex. 16.10 de Morettin e Bussab (inflação 1961–1979, n = 10)", "Morettin & Bussab Ex. 16.10 (inflation 1961–1979, n = 10)"),
      simulado = FALSE,
      usa_aba1 = FALSE,
      permite_log_x = FALSE,
      permite_log_y = TRUE,
      forma_padrao = "nivel_nivel",
      sigma_huber = NULL,
      eixo_x = tr("Tempo codificado t (−9 a 9)", "Coded time t (−9 to 9)"),
      eixo_y = tr("Índice de inflação Y", "Inflation index Y"),
      df = df_inflacao,
      nota = tr(
        paste(
          "Tabela 16.6 (p. 475, onde 1971–1979 saíram impressos com sinal negativo em t, corrigidos na Tabela 16.7, p. 477).",
          "Em nível-nível, a curva exponencial produz resíduos em U acentuado. Mude a forma funcional para Log-nível",
          "(ln Y ~ X) para obter ŷ* = 5,27 + 0,28·t (eq. 16.74; IC 95% de α = e^α* em [153,40; 247,54], Prob. 16.36) e",
          "notar que mesmo após o log resta uma oscilação sistemática nos resíduos (Fig. 16.14)."
        ),
        paste(
          "Table 16.6 (p. 475, where 1971–1979 were misprinted with negative signs on t, corrected in Table 16.7, p. 477).",
          "In level-level form, exponential growth creates a sharp U-shaped residual pattern. Switch functional form to",
          "Log-level (ln Y ~ X) to obtain ŷ* = 5.27 + 0.28·t (eq. 16.74; 95% CI for α = e^α* in [153.40, 247.54], Prob. 16.36)",
          "and observe that systematic curvature still remains in the log-scale residuals (Fig. 16.14)."
        )
      )
    ),
    af_14_6_fecund = list(
      rotulo = tr(
        "Agresti e Finlay, Exs. 14.6–14.9: fecundidade × PIB (curvatura e funil, n = 39)",
        "Agresti & Finlay, Exs. 14.6–14.9: fertility × GDP (curvature and funnel, n = 39)"
      ),
      curto = tr("Exs. 14.6–14.9 de Agresti e Finlay (fecundidade × PIB, n = 39)", "Agresti & Finlay Exs. 14.6–14.9 (fertility × GDP, n = 39)"),
      simulado = FALSE,
      usa_aba1 = FALSE,
      permite_log_x = TRUE,
      permite_log_y = TRUE,
      forma_padrao = "nivel_nivel",
      sigma_huber = NULL,
      eixo_x = tr("PIB per capita X (US$ 10 mil)", "GDP per capita X (US$ 10,000s)"),
      eixo_y = tr("Taxa de fecundidade Y", "Fertility rate Y"),
      df = pr_mqo$af_14_6_fecund$df,
      nota = tr(
        paste(
          "Seções 14.5 e 14.6 (pp. 463–473): em nível-nível (R² = 31,8%), nações de PIB baixo exibem resíduos positivos",
          "altos e dispersão muito maior que economias ricas. Compare Log-nível (ln Y ~ X, R² = 38,3%), Nível-log (R² = 46,6%)",
          "e Log-log (ln Y ~ ln X, elasticidade constante, R² = 50,5%), que lineariza a queda sem prever fecundidade negativa."
        ),
        paste(
          "Sections 14.5 and 14.6 (pp. 463–473): in level-level form (R² = 31.8%), low-GDP nations display large positive",
          "residuals and much wider spread than rich economies. Compare Log-level (ln Y ~ X, R² = 38.3%), Level-log (R² = 46.6%)",
          "and Log-log (ln Y ~ ln X, constant elasticity, R² = 50.5%), which linearizes the decay without predicting negative fertility."
        )
      )
    ),
    mb_16_13_vento = list(
      rotulo = tr(
        "Morettin e Bussab, Ex. 16.13: vento na Filadélfia (outlier e reta resistente, n = 15)",
        "Morettin & Bussab, Ex. 16.13: Philadelphia wind speed (outlier & resistant line, n = 15)"
      ),
      curto = tr("Ex. 16.13 de Morettin e Bussab (vento na Filadélfia, n = 15)", "Morettin & Bussab Ex. 16.13 (Philadelphia wind, n = 15)"),
      simulado = FALSE,
      usa_aba1 = FALSE,
      permite_log_x = TRUE,
      permite_log_y = TRUE,
      forma_padrao = "nivel_nivel",
      sigma_huber = NULL,
      eixo_x = tr("Dia de dezembro de 1974 (t)", "Day of December 1974 (t)"),
      eixo_y = tr("Velocidade do vento Y", "Wind speed Y"),
      df = df_vento,
      nota = tr(
        paste(
          "Tabela 16.8 (p. 483; Graedel e Kleiner, 1985): o dia t = 2 registra v₂ = 61,1, puxando o MQO para",
          "v̂ = 30,03 − 1,45·t (eq. 16.79). Ative as retas resistentes/robustas: a reta de três grupos de medianas",
          "(seção 16.7) fornece ṽ = 21,56 − 0,92·t (eq. 16.80), próxima ao MQO sem o ponto atípico (19,98 − 0,55·t)."
        ),
        paste(
          "Table 16.8 (p. 483; Graedel & Kleiner, 1985): day t = 2 records v₂ = 61.1, pulling OLS to",
          "v̂ = 30.03 − 1.45·t (eq. 16.79). Toggle resistant/robust lines: the three-group median line",
          "(section 16.7) yields ṽ = 21.56 − 0.92·t (eq. 16.80), close to OLS without the outlier (19.98 − 0.55·t)."
        )
      )
    ),
    cb_12_4_poto_erro = list(
      rotulo = tr(
        "Casella e Berger, Exs. 12.4.2 e 12.4.4: potoroos COM erro O₂ = 18 → 10 (n = 23)",
        "Casella & Berger, Exs. 12.4.2 & 12.4.4: potoroos WITH typo O₂ = 18 → 10 (n = 23)"
      ),
      curto = tr("Potoroos com erro de digitação (Casella e Berger, Tab. 12.4.1, n = 23)", "Potoroos with data-entry typo (Casella & Berger, Tab. 12.4.1, n = 23)"),
      simulado = FALSE,
      usa_aba1 = FALSE,
      permite_log_x = TRUE,
      permite_log_y = TRUE,
      forma_padrao = "nivel_nivel",
      sigma_huber = sigma_poto_limpo,
      eixo_x = tr("% de O2 na bolsa (X)", "Pouch % O2 (X)"),
      eixo_y = tr("% de CO2 na bolsa (Y)", "Pouch % CO2 (Y)"),
      df = df_poto_erro,
      nota = tr(
        paste(
          "Seção 12.4 (Tabela 12.4.1): o animal 15 teve O₂ digitado como 10 em vez de 18, criando alavancagem extrema",
          "(h₁₅ = 0,787 > 3p/n = 0,261) e distância de Cook D₁₅ = 35,10. O MQO colapsa de 18,67 − 0,89·x para 6,41 − 0,23·x",
          "(ponto de ruptura 0%), enquanto o LAD (15,95 − 0,75·x) e o M-estimador de Huber (14,67 − 0,68·x) preservam a direção."
        ),
        paste(
          "Section 12.4 (Table 12.4.1): animal 15 had O₂ mistyped as 10 instead of 18, creating extreme leverage",
          "(h₁₅ = 0.787 > 3p/n = 0.261) and Cook's distance D₁₅ = 35.10. OLS collapses from 18.67 − 0.89·x to 6.41 − 0.23·x",
          "(0% breakdown point), whereas LAD (15.95 − 0.75·x) and Huber's M-estimator (14.67 − 0.68·x) preserve the negative slope."
        )
      )
    ),
    cb_12_4_poto_limpo = list(
      rotulo = tr(
        "Casella e Berger, Tabela 12.4.1: potoroos originais sem erro (n = 23)",
        "Casella & Berger, Table 12.4.1: clean potoroos data without typo (n = 23)"
      ),
      curto = tr("Potoroos originais (Casella e Berger, Tab. 12.4.1, n = 23)", "Clean potoroos data (Casella & Berger, Tab. 12.4.1, n = 23)"),
      simulado = FALSE,
      usa_aba1 = FALSE,
      permite_log_x = TRUE,
      permite_log_y = TRUE,
      forma_padrao = "nivel_nivel",
      sigma_huber = sigma_poto_limpo,
      eixo_x = tr("% de O2 na bolsa (X)", "Pouch % O2 (X)"),
      eixo_y = tr("% de CO2 na bolsa (Y)", "Pouch % CO2 (Y)"),
      df = df_poto_limpo,
      nota = tr(
        paste(
          "Dados originais sem o erro de digitação: MQO (18,67 − 0,89·x), LAD (18,59 − 0,89·x) e M-estimador de Huber",
          "com k = 1,5·σ̂ (18,50 − 0,89·x) praticamente coincidem. Na simulação do Ex. 12.4.5 (n = 5, erros normais), o",
          "M-estimador teve eficiência de 0,98 em relação ao MQO; a do LAD é de só 64% (2/π, assintótica)."
        ),
        paste(
          "Original data without the typo: OLS (18.67 − 0.89·x), LAD (18.59 − 0.89·x) and Huber's M-estimator",
          "with k = 1.5·σ̂ (18.50 − 0.89·x) virtually coincide. In the Ex. 12.4.5 simulation (n = 5, normal errors), the",
          "M-estimator had efficiency 0.98 relative to OLS, whereas LAD's is only 64% (2/π, asymptotic)."
        )
      )
    ),
    sim_linear = list(
      rotulo = tr("Simulação: linear homocedástico (referência ideal)", "Simulation: homoscedastic linear (ideal baseline)"),
      curto = tr("Simulação linear homocedástica", "Homoscedastic linear simulation"),
      simulado = TRUE,
      cenario_sim = "linear",
      usa_aba1 = FALSE,
      permite_log_x = TRUE,
      permite_log_y = TRUE,
      forma_padrao = "nivel_nivel",
      sigma_huber = NULL,
      eixo_x = "X",
      eixo_y = "Y",
      df = NULL,
      nota = tr(
        "Processo gerador linear com erros normais homocedásticos (n = 60): nuvem horizontal sem padrão em torno de zero.",
        "Linear data generating process with homoscedastic normal errors (n = 60): featureless horizontal band around zero."
      )
    ),
    sim_quadratico = list(
      rotulo = tr("Simulação: curva quadrática omitida (violação de linearidade)", "Simulation: omitted quadratic curve (non-linearity)"),
      curto = tr("Simulação quadrática (não linearidade)", "Quadratic simulation (non-linearity)"),
      simulado = TRUE,
      cenario_sim = "quadratico",
      usa_aba1 = FALSE,
      permite_log_x = TRUE,
      permite_log_y = TRUE,
      forma_padrao = "nivel_nivel",
      sigma_huber = NULL,
      eixo_x = "X",
      eixo_y = "Y",
      df = NULL,
      nota = tr(
        "Média verdadeira quadrática ajustada por reta simples (n = 60): R² pode continuar alto, mas os resíduos formam arco em U.",
        "Quadratic true mean fitted by a straight line (n = 60): R² can remain high, yet residuals form a clear U-shaped arc."
      )
    ),
    sim_heteroced = list(
      rotulo = tr("Simulação: variância em leque (heterocedasticidade)", "Simulation: fan-shaped variance (heteroscedasticity)"),
      curto = tr("Simulação heterocedástica em leque", "Fan-shaped heteroscedastic simulation"),
      simulado = TRUE,
      cenario_sim = "heteroced",
      usa_aba1 = FALSE,
      permite_log_x = TRUE,
      permite_log_y = TRUE,
      forma_padrao = "nivel_nivel",
      sigma_huber = NULL,
      eixo_x = "X",
      eixo_y = "Y",
      df = NULL,
      nota = tr(
        "Desvio padrão condicional cresce linearmente com X (n = 60): abertura em funil nos resíduos e rejeição em Breusch-Pagan.",
        "Conditional standard deviation grows linearly with X (n = 60): funnel opening in residuals and Breusch-Pagan rejection."
      )
    ),
    sim_outlier = list(
      rotulo = tr("Simulação: ponto influente de alta alavancagem", "Simulation: high-leverage influential point"),
      curto = tr("Simulação com ponto influente", "Simulation with influential outlier"),
      simulado = TRUE,
      cenario_sim = "outlier",
      usa_aba1 = FALSE,
      permite_log_x = TRUE,
      permite_log_y = TRUE,
      forma_padrao = "nivel_nivel",
      sigma_huber = NULL,
      eixo_x = "X",
      eixo_y = "Y",
      df = NULL,
      nota = tr(
        "Amostra linear (n = 45) contaminada por 1 ponto com X extremo e Y discrepante: observe Cook Dᵢ e compare MQO vs. LAD/Huber.",
        "Linear sample (n = 45) contaminated by 1 observation with extreme X and discordant Y: inspect Cook's Dᵢ and OLS vs. LAD/Huber."
      )
    )
  )
}

# Base padronizada reutilizável para simulações das Abas 1, 2 e 3
gerar_base_reg <- function(n_max = 250L) {
  list(
    u_x = stats::runif(n_max, min = 1, max = 10),
    z_e = stats::rnorm(n_max)
  )
}

montar_df_simulado_reg <- function(base_z, n = 40L, beta0 = 10, beta1 = 2.0, sigma_e = 4,
                                   cenario = c("linear", "quadratico", "heteroced", "outlier")) {
  cenario <- match.arg(cenario)
  n <- max(6L, min(as.integer(n), length(base_z$u_x)))
  x <- base_z$u_x[seq_len(n)]
  z <- base_z$z_e[seq_len(n)]

  e <- if (identical(cenario, "heteroced")) {
    z * (0.25 * sigma_e * (0.4 + 0.55 * x))
  } else {
    z * sigma_e
  }

  y <- if (identical(cenario, "quadratico")) {
    pmax(0.5, beta0 + beta1 * x + 0.65 * (x - 5.5)^2 + e)
  } else {
    beta0 + beta1 * x + e
  }

  if (identical(cenario, "outlier")) {
    x[n] <- 13.5
    y[n] <- beta0 + beta1 * 13.5 - 5.5 * max(sigma_e, 2)
  }

  data.frame(x = x, y = y, stringsAsFactors = FALSE)
}

# Formas funcionais (Wooldridge, Cap. 2, seção 2.4, Tabela 2.3; Morettin e Bussab, seção 16.6.2)
aplicar_forma_funcional <- function(df, forma = c("nivel_nivel", "log_nivel", "nivel_log", "log_log"),
                                    eixo_x = "X", eixo_y = "Y") {
  forma <- match.arg(forma)
  usa_lx <- forma %in% c("nivel_log", "log_log")
  usa_ly <- forma %in% c("log_nivel", "log_log")

  if (usa_lx && any(df$x <= 0)) {
    return(list(valido = FALSE, msg = tr(
      "Esta amostra contém valores X ≤ 0; escolha Nível-nível ou Log-nível.",
      "This dataset contains X ≤ 0 values; select Level-level or Log-level."
    )))
  }
  if (usa_ly && any(df$y <= 0)) {
    return(list(valido = FALSE, msg = tr(
      "Esta amostra contém valores Y ≤ 0; escolha Nível-nível ou Nível-log.",
      "This dataset contains Y ≤ 0 values; select Level-level or Level-log."
    )))
  }

  x_tr <- if (usa_lx) log(df$x) else df$x
  y_tr <- if (usa_ly) log(df$y) else df$y
  rot_x <- if (usa_lx) sprintf("ln(%s)", eixo_x) else eixo_x
  rot_y <- if (usa_ly) sprintf("ln(%s)", eixo_y) else eixo_y

  leitura <- function(b1) {
    switch(forma,
      nivel_nivel = sprintf(
        tr("+1 em X associa-se a %s em ŷ (nível-nível)", "+1 in X is associated with %s in ŷ (level-level)"),
        fmt_num(b1, 3)
      ),
      log_nivel = sprintf(
        tr("+1 em X associa-se a ≈ %s%% em Y (semielasticidade 100·β̂₁)", "+1 in X is associated with ≈ %s%% in Y (semi-elasticity 100·β̂₁)"),
        fmt_num(100 * b1, 2)
      ),
      nivel_log = sprintf(
        tr("+1%% em X associa-se a ≈ %s em Y (β̂₁ / 100)", "+1%% in X is associated with ≈ %s in Y (β̂₁ / 100)"),
        fmt_num(b1 / 100, 4)
      ),
      log_log = sprintf(
        tr("+1%% em X associa-se a ≈ %s%% em Y (elasticidade constante β̂₁)", "+1%% in X is associated with ≈ %s%% in Y (constant elasticity β̂₁)"),
        fmt_num(b1, 3)
      )
    )
  }

  list(
    valido = TRUE,
    forma = forma,
    df = data.frame(x = x_tr, y = y_tr, x_orig = df$x, y_orig = df$y, stringsAsFactors = FALSE),
    eixo_x = rot_x,
    eixo_y = rot_y,
    leitura_fn = leitura
  )
}

# Reta resistente de três grupos (Morettin e Bussab, seção 16.7, eqs. 16.76–16.78)
reta_resistente_mb <- function(x, y) {
  ord <- order(x, y)
  xo <- x[ord]
  yo <- y[ord]
  n <- length(xo)
  k <- n %/% 3L
  rem <- n %% 3L
  n_e <- if (rem == 2L) k + 1L else k
  n_c <- if (rem == 1L) k + 1L else k
  n_d <- if (rem == 2L) k + 1L else k

  idx_e <- seq_len(n_e)
  idx_c <- seq.int(n_e + 1L, n_e + n_c)
  idx_d <- seq.int(n_e + n_c + 1L, n)

  xe <- stats::median(xo[idx_e]); ye <- stats::median(yo[idx_e])
  xc <- stats::median(xo[idx_c]); yc <- stats::median(yo[idx_c])
  xd <- stats::median(xo[idx_d]); yd <- stats::median(yo[idx_d])

  b0 <- if (abs(xd - xe) > 1e-12) (yd - ye) / (xd - xe) else 0
  a0 <- ((ye - b0 * xe) + (yc - b0 * xc) + (yd - b0 * xd)) / 3

  list(
    a0 = a0,
    b0 = b0,
    tamanhos = c(E = n_e, C = n_c, D = n_d),
    resumos = data.frame(grupo = c("E", "C", "D"), x = c(xe, xc, xd), y = c(ye, yc, yd), stringsAsFactors = FALSE)
  )
}

# Estimador LAD exato em regressão simples (Casella e Berger, seção 12.4, eq. 12.4.1)
ajustar_lad_simples <- function(x, y) {
  pares <- utils::combn(length(x), 2L)
  dx <- x[pares[2L, ]] - x[pares[1L, ]]
  ok <- abs(dx) > 1e-12
  if (!any(ok)) {
    med_y <- stats::median(y)
    return(list(a = med_y, b = 0, sae = sum(abs(y - med_y))))
  }
  pares <- pares[, ok, drop = FALSE]
  b_cand <- (y[pares[2L, ]] - y[pares[1L, ]]) / (x[pares[2L, ]] - x[pares[1L, ]])
  a_cand <- y[pares[1L, ]] - b_cand * x[pares[1L, ]]
  mat_pred <- matrix(a_cand, nrow = length(x), ncol = length(a_cand), byrow = TRUE) + outer(x, b_cand)
  somas <- colSums(abs(y - mat_pred))
  idx <- which.min(somas)
  list(a = a_cand[idx], b = b_cand[idx], sae = somas[idx])
}

# M-estimador de Huber por IRLS funcional sem laços (Casella e Berger, seção 12.4, eq. 12.4.6)
ajustar_huber_simples <- function(x, y, k_mult = 1.5, sigma_escala = NULL, n_iter = 60L) {
  lad_ini <- ajustar_lad_simples(x, y)
  fit_ols <- stats::lm(y ~ x)
  s_ols <- summary(fit_ols)$sigma

  s_uso <- if (!is.null(sigma_escala) && is.finite(sigma_escala) && sigma_escala > 0) {
    sigma_escala
  } else {
    r_lad <- y - (lad_ini$a + lad_ini$b * x)
    s_mad <- 1.4826 * stats::median(abs(r_lad - stats::median(r_lad)))
    if (is.finite(s_mad) && s_mad > 0.05 * s_ols) s_mad else s_ols
  }
  corte <- max(k_mult * s_uso, 1e-8)

  par_fin <- purrr::reduce(
    seq_len(n_iter),
    .init = c(lad_ini$a, lad_ini$b),
    .f = \(par_at, iter) {
      r <- y - (par_at[1L] + par_at[2L] * x)
      w <- ifelse(abs(r) <= corte, 1, corte / pmax(abs(r), 1e-12))
      unname(stats::coef(stats::lm(y ~ x, weights = w)))
    }
  )

  list(a = par_fin[1L], b = par_fin[2L], escala = s_uso, corte = corte)
}

# Gráfico Q-Q normal na convenção de Morettin e Bussab: p_i = (i - 0,5) / n (type = 5)
calcular_qq_tipo5 <- function(residuos) {
  n <- length(residuos)
  ord <- order(residuos)
  r_ord <- residuos[ord]
  p_i <- (seq_len(n) - 0.5) / n
  z_teo <- stats::qnorm(p_i)
  q_y <- stats::quantile(residuos, probs = c(0.25, 0.75), type = 5, names = FALSE)
  q_x <- stats::qnorm(c(0.25, 0.75))
  incl <- (q_y[2L] - q_y[1L]) / (q_x[2L] - q_x[1L])
  inter <- q_y[1L] - incl * q_x[1L]
  list(
    df = data.frame(obs = ord, teorico = z_teo, observado = r_ord, stringsAsFactors = FALSE),
    intercepto = inter,
    inclinacao = incl
  )
}

# Ajuste completo de MQO, decomposição, diagnósticos, HC0–HC3, Breusch-Pagan, White e retas robustas
calcular_mqo_completo <- function(df, alpha = 0.05, beta0_h0 = 0, rotulo_curto = "",
                                  eixo_x = "X", eixo_y = "Y", digitos = 2L, sigma_huber = NULL) {
  x <- as.numeric(df$x)
  y <- as.numeric(df$y)
  n <- length(x)
  gl_reg <- 1L
  gl_res <- n - 2L
  gl_tot <- n - 1L

  x_bar <- mean(x)
  y_bar <- mean(y)
  xc <- x - x_bar
  yc <- y - y_bar
  sxx <- sum(xc^2)
  syy <- sum(yc^2)
  sxy <- sum(xc * yc)

  fit <- stats::lm(y ~ x, data = df)
  sm <- summary(fit)
  ci <- stats::confint(fit, level = 1 - alpha)

  alpha_hat <- unname(stats::coef(fit)[1L])
  beta_hat <- unname(stats::coef(fit)[2L])
  ajustados <- unname(stats::fitted(fit))
  residuos <- limpar_zero(unname(stats::residuals(fit)))

  sq_res <- sum(residuos^2)
  sq_tot <- syy
  sq_reg <- max(0, sq_tot - sq_res)
  qm_reg <- sq_reg / gl_reg
  qm_res <- sq_res / gl_res
  qm_tot <- sq_tot / gl_tot

  s_e <- sqrt(qm_res)
  s_y <- sqrt(qm_tot)
  s_x <- stats::sd(x)
  r_corr <- if (sxx > 0 && syy > 0) sxy / sqrt(sxx * syy) else 0
  r2 <- if (sq_tot > 0) sq_reg / sq_tot else 0
  r2_adj <- 1 - (1 - r2) * gl_tot / gl_res

  ep_alpha <- s_e * sqrt(sum(x^2) / (n * sxx))
  ep_beta <- s_e / sqrt(sxx)
  t_alpha <- alpha_hat / ep_alpha
  p_alpha <- 2 * stats::pt(abs(t_alpha), df = gl_res, lower.tail = FALSE)
  t_beta0 <- beta_hat / ep_beta
  p_beta0 <- 2 * stats::pt(abs(t_beta0), df = gl_res, lower.tail = FALSE)

  t_beta_h0 <- (beta_hat - beta0_h0) / ep_beta
  p_beta_h0 <- 2 * stats::pt(abs(t_beta_h0), df = gl_res, lower.tail = FALSE)
  t_crit <- stats::qt(1 - alpha / 2, df = gl_res)

  f_val <- qm_reg / qm_res
  f_crit <- stats::qf(1 - alpha, df1 = gl_reg, df2 = gl_res)
  p_f <- stats::pf(f_val, df1 = gl_reg, df2 = gl_res, lower.tail = FALSE)

  # Teste equivalente da correlação (Agresti e Finlay, seção 9.5, p. 282)
  t_corr <- r_corr * sqrt(gl_res / pmax(1 - r_corr^2, 1e-15))

  # Regressão inversa de X em Y convertida para o plano (X, Y) (Casella e Berger, seção 11.3.1)
  b_xy <- if (syy > 0) sxy / syy else NA_real_
  a_xy <- x_bar - b_xy * y_bar
  inv_valida <- is.finite(b_xy) && abs(b_xy) > 1e-8
  beta_inv_y <- if (inv_valida) 1 / b_xy else NA_real_
  alpha_inv_y <- if (inv_valida) -a_xy / b_xy else NA_real_

  # Reta pela origem y = beta_tilde * x (Morettin e Bussab, seção 16.6.1; Wooldridge, seção 2.6)
  soma_x2 <- sum(x^2)
  soma_y2 <- sum(y^2)
  soma_xy <- sum(x * y)
  beta_orig <- soma_xy / soma_x2
  res_orig <- y - beta_orig * x
  sq_res_orig <- sum(res_orig^2)
  se_orig <- sqrt(sq_res_orig / (n - 1L))
  ep_beta_orig <- se_orig / sqrt(soma_x2)
  t_beta_orig <- beta_orig / ep_beta_orig
  ic_beta_orig <- beta_orig + c(-1, 1) * stats::qt(1 - alpha / 2, df = n - 1L) * ep_beta_orig
  r2_orig_nao_cent <- if (soma_y2 > 0) 1 - sq_res_orig / soma_y2 else NA_real_
  r2_orig_cent <- if (sq_tot > 0) 1 - sq_res_orig / sq_tot else NA_real_

  # Alavancagem, resíduos padronizados (eq. 16.61), estudentizados (eq. 16.62), Cook e DFFITS
  h_ii <- 1 / n + (xc^2) / sxx
  z_pad <- residuos / s_e
  r_stud_int <- residuos / (s_e * sqrt(pmax(1 - h_ii, 1e-12)))
  r_stud_ext <- unname(stats::rstudent(fit))
  cook_d <- (r_stud_int^2 / 2) * (h_ii / pmax(1 - h_ii, 1e-12))
  dffits_val <- r_stud_ext * sqrt(h_ii / pmax(1 - h_ii, 1e-12))

  # Erros-padrão robustos à heterocedasticidade HC0–HC3 (White, 1980a; MacKinnon e White, 1985; A&P Cap. 8)
  u2 <- residuos^2
  ep_hc0 <- sqrt(sum((xc^2) * u2) / (sxx^2))
  ep_hc1 <- sqrt((n / gl_res) * sum((xc^2) * u2) / (sxx^2))
  ep_hc2 <- sqrt(sum((xc^2) * (u2 / pmax(1 - h_ii, 1e-12))) / (sxx^2))
  ep_hc3 <- sqrt(sum((xc^2) * (u2 / pmax((1 - h_ii)^2, 1e-12))) / (sxx^2))
  ep_max_ap <- max(ep_beta, ep_hc2)

  # Testes de Breusch-Pagan / Koenker (Wooldridge, seção 8.3, eqs. 8.14–8.16) e White especial (eq. 8.20)
  fit_bp <- stats::lm(u2 ~ x)
  r2_bp <- summary(fit_bp)$r.squared
  lm_bp <- n * r2_bp
  p_lm_bp <- stats::pchisq(lm_bp, df = 1L, lower.tail = FALSE)
  f_bp <- (r2_bp / 1) / ((1 - r2_bp) / (n - 2L))
  p_f_bp <- stats::pf(f_bp, df1 = 1L, df2 = n - 2L, lower.tail = FALSE)

  if (n > 4L && stats::sd(ajustados) > 1e-10) {
    fit_wh <- stats::lm(u2 ~ ajustados + I(ajustados^2))
    r2_wh <- summary(fit_wh)$r.squared
    lm_wh <- n * r2_wh
    p_lm_wh <- stats::pchisq(lm_wh, df = 2L, lower.tail = FALSE)
    f_wh <- (r2_wh / 2) / ((1 - r2_wh) / (n - 3L))
    p_f_wh <- stats::pf(f_wh, df1 = 2L, df2 = n - 3L, lower.tail = FALSE)
  } else {
    r2_wh <- NA_real_; lm_wh <- NA_real_; p_lm_wh <- NA_real_; f_wh <- NA_real_; p_f_wh <- NA_real_
  }

  # Retas resistentes e robustas
  res_mb <- reta_resistente_mb(x, y)
  lad <- ajustar_lad_simples(x, y)
  huber <- ajustar_huber_simples(x, y, k_mult = 1.5, sigma_escala = sigma_huber)

  list(
    df = data.frame(
      obs = seq_len(n), x = x, y = y, ajustado = ajustados,
      residuo = residuos, z_pad = z_pad, r_stud = r_stud_int, r_ext = r_stud_ext,
      h_ii = h_ii, cook_d = cook_d, dffits = dffits_val,
      stringsAsFactors = FALSE
    ),
    fit = fit,
    n = n,
    alpha = alpha,
    beta0_h0 = beta0_h0,
    rotulo_curto = rotulo_curto,
    eixo_x = eixo_x,
    eixo_y = eixo_y,
    digitos = digitos,
    x_bar = x_bar,
    y_bar = y_bar,
    sxx = sxx,
    syy = syy,
    sxy = sxy,
    s_x = s_x,
    s_y = s_y,
    s_e = s_e,
    alpha_hat = alpha_hat,
    beta_hat = beta_hat,
    ep_alpha = ep_alpha,
    ep_beta = ep_beta,
    t_alpha = t_alpha,
    p_alpha = p_alpha,
    t_beta0 = t_beta0,
    p_beta0 = p_beta0,
    t_beta_h0 = t_beta_h0,
    p_beta_h0 = p_beta_h0,
    t_crit = t_crit,
    rejeita_h0 = abs(t_beta_h0) > t_crit,
    ic_alpha = unname(ci[1L, ]),
    ic_beta = unname(ci[2L, ]),
    r_corr = r_corr,
    t_corr = t_corr,
    r2 = r2,
    r2_adj = r2_adj,
    gl_reg = gl_reg,
    gl_res = gl_res,
    gl_tot = gl_tot,
    sq_reg = sq_reg,
    sq_res = sq_res,
    sq_tot = sq_tot,
    qm_reg = qm_reg,
    qm_res = qm_res,
    qm_tot = qm_tot,
    f_val = f_val,
    f_crit = f_crit,
    p_f = p_f,
    soma_res = limpar_zero(sum(residuos)),
    soma_x_res = limpar_zero(sum(x * residuos)),
    inv_valida = inv_valida,
    alpha_inv_y = alpha_inv_y,
    beta_inv_y = beta_inv_y,
    b_xy = b_xy,
    beta_orig = beta_orig,
    sq_res_orig = sq_res_orig,
    se_orig = se_orig,
    ep_beta_orig = ep_beta_orig,
    t_beta_orig = t_beta_orig,
    ic_beta_orig = ic_beta_orig,
    r2_orig_nao_cent = r2_orig_nao_cent,
    r2_orig_cent = r2_orig_cent,
    ep_hc0 = ep_hc0,
    ep_hc1 = ep_hc1,
    ep_hc2 = ep_hc2,
    ep_hc3 = ep_hc3,
    ep_max_ap = ep_max_ap,
    r2_bp = r2_bp,
    lm_bp = lm_bp,
    p_lm_bp = p_lm_bp,
    f_bp = f_bp,
    p_f_bp = p_f_bp,
    r2_wh = r2_wh,
    lm_wh = lm_wh,
    p_lm_wh = p_lm_wh,
    f_wh = f_wh,
    p_f_wh = p_f_wh,
    resistente = res_mb,
    lad = lad,
    huber = huber
  )
}

# Faixas de confiança para E(Y|X), predição para nova Y0 e bandas simultâneas (Bonferroni e Scheffé)
calcular_faixas_inferencia <- function(reg, z_pred, alpha = reg$alpha, m_bonf = 3L) {
  x_min <- min(reg$df$x)
  x_max <- max(reg$df$x)
  margem_x <- 0.06 * max(x_max - x_min, 1e-6)
  lo_g <- min(x_min - margem_x, z_pred - margem_x)
  hi_g <- max(x_max + margem_x, z_pred + margem_x)
  x_seq <- seq(lo_g, hi_g, length.out = 120L)

  m_bonf <- max(1L, as.integer(m_bonf))
  t_pont <- stats::qt(1 - alpha / 2, df = reg$gl_res)
  t_bonf <- stats::qt(1 - alpha / (2 * m_bonf), df = reg$gl_res)
  m_scheffe <- sqrt(2 * stats::qf(1 - alpha, df1 = 2L, df2 = reg$gl_res))

  # Menor m em que Bonferroni fica mais largo que a banda inteira de Scheffé
  cand_m <- seq_len(25L)
  mults_cand <- stats::qt(1 - alpha / (2 * cand_m), df = reg$gl_res)
  idx_cruz <- which(mults_cand > m_scheffe)
  m_cruzamento <- if (length(idx_cruz) > 0L) cand_m[idx_cruz[1L]] else NA_integer_

  ep_media_x <- reg$s_e * sqrt(1 / reg$n + ((x_seq - reg$x_bar)^2) / reg$sxx)
  ep_pred_x <- reg$s_e * sqrt(1 + 1 / reg$n + ((x_seq - reg$x_bar)^2) / reg$sxx)
  y_fit_x <- reg$alpha_hat + reg$beta_hat * x_seq

  ep_media_z <- reg$s_e * sqrt(1 / reg$n + ((z_pred - reg$x_bar)^2) / reg$sxx)
  ep_pred_z <- reg$s_e * sqrt(1 + 1 / reg$n + ((z_pred - reg$x_bar)^2) / reg$sxx)
  y_hat_z <- reg$alpha_hat + reg$beta_hat * z_pred

  list(
    faixas = data.frame(
      x = x_seq,
      fit = y_fit_x,
      ic_inf = y_fit_x - t_pont * ep_media_x,
      ic_sup = y_fit_x + t_pont * ep_media_x,
      ip_inf = y_fit_x - t_pont * ep_pred_x,
      ip_sup = y_fit_x + t_pont * ep_pred_x,
      bonf_inf = y_fit_x - t_bonf * ep_media_x,
      bonf_sup = y_fit_x + t_bonf * ep_media_x,
      sch_inf = y_fit_x - m_scheffe * ep_media_x,
      sch_sup = y_fit_x + m_scheffe * ep_media_x,
      stringsAsFactors = FALSE
    ),
    z_pred = z_pred,
    extrapolado = (z_pred < x_min - 1e-9) || (z_pred > x_max + 1e-9),
    x_min = x_min,
    x_max = x_max,
    y_hat_z = y_hat_z,
    ep_media_z = ep_media_z,
    ep_pred_z = ep_pred_z,
    t_pont = t_pont,
    t_bonf = t_bonf,
    m_bonf = m_bonf,
    m_scheffe = m_scheffe,
    m_cruzamento = m_cruzamento,
    ic_z = y_hat_z + c(-1, 1) * t_pont * ep_media_z,
    ip_z = y_hat_z + c(-1, 1) * t_pont * ep_pred_z,
    bonf_z = y_hat_z + c(-1, 1) * t_bonf * ep_media_z,
    scheffe_z = y_hat_z + c(-1, 1) * m_scheffe * ep_media_z
  )
}

# Cenários estruturais da Aba 4 (CEF, Eicker-Huber-White HC0–HC3, OVB e EIV)
cenarios_alem_reg <- function() {
  list(
    funil_heteroced = list(
      rotulo = tr(
        "CEF linear com variância em leque: Var(u | X) cresce com X",
        "Linear CEF with fan variance: Var(u | X) grows with X"
      ),
      nota = tr(
        paste(
          "E[Y | X] = 10 + 2·X é exatamente linear, mas DP(u | X) cresce com X (Wooldridge, Ex. 2.13 e seção 8.1).",
          "O estimador β̂₁ continua não viesado e consistente, porém o erro-padrão clássico de MQO subestima a incerteza",
          "real e derruba a cobertura do IC de 95%."
        ),
        paste(
          "E[Y | X] = 10 + 2·X is strictly linear, yet SD(u | X) grows with X (Wooldridge, Ex. 2.13 and section 8.1).",
          "The OLS slope β̂₁ remains unbiased and consistent, whereas the classical OLS standard error understates true",
          "sampling variability and lowers 95% CI coverage."
        )
      )
    ),
    cef_concava = list(
      rotulo = tr(
        "CEF côncava com ruído homocedástico: heterocedasticidade induzida (A&P eq. 3.1.9)",
        "Concave CEF with homoscedastic noise: induced heteroscedasticity (A&P eq. 3.1.9)"
      ),
      nota = tr(
        paste(
          "E[Y | X] = 6 + 14·ln(X) tem retornos decrescentes e erro estrutural homocedástico. Pelo Teorema Regressão-CEF",
          "(Angrist e Pischke, Teo. 3.1.6; White, 1980b), o MQO estima a melhor aproximação linear MMSE da CEF; contudo,",
          "a diferença (E[Y | X] − α − βX)² é maior nas bordas de X, criando heterocedasticidade natural no resíduo de projeção."
        ),
        paste(
          "E[Y | X] = 6 + 14·ln(X) exhibits diminishing returns with homoscedastic structural noise. By the Regression-CEF",
          "Theorem (Angrist & Pischke, Thm. 3.1.6; White, 1980b), OLS estimates the MMSE best linear approximation to the CEF;",
          "however, (E[Y | X] − α − βX)² is larger near the edges of X, inducing natural heteroscedasticity in the projection error."
        )
      )
    ),
    alavancagem_assimetrica = list(
      rotulo = tr(
        "X assimétrico sob homocedasticidade: viés de amostra finita em HC₀/HC₁ (A&P seção 8.1)",
        "Skewed X under homoscedasticity: finite-sample downward bias in HC₀/HC₁ (A&P section 8.1)"
      ),
      nota = tr(
        paste(
          "X segue distribuição log-normal deslocada (pontos de alta alavancagem hᵢᵢ) com erros homocedásticos.",
          "Como E[êᵢ²] = σ²(1 − hᵢᵢ) < σ², HC₀ e HC₁ ficam viesados para baixo em amostra pequena (Chesher e Jewitt, 1987);",
          "HC₂ divide por (1 − hᵢᵢ), HC₃ por (1 − hᵢᵢ)² e a regra máx(HC₂, MQO) protege a taxa de rejeição."
        ),
        paste(
          "X follows a shifted log-normal distribution (high-leverage hᵢᵢ points) with homoscedastic errors.",
          "Because E[êᵢ²] = σ²(1 − hᵢᵢ) < σ², HC₀ and HC₁ are biased downward in small samples (Chesher & Jewitt, 1987);",
          "HC₂ divides by (1 − hᵢᵢ), HC₃ by (1 − hᵢᵢ)², and the max(HC₂, OLS) rule protects the rejection rate."
        )
      )
    ),
    linear_homoced = list(
      rotulo = tr(
        "CEF linear e homocedástica com X uniforme (benchmark Gauss-Markov / BLUE)",
        "Linear homoscedastic CEF with uniform X (Gauss-Markov / BLUE benchmark)"
      ),
      nota = tr(
        paste(
          "Todas as hipóteses SLR.1–SLR.5 valem: o MQO é BLUE (Teorema de Gauss-Markov, Casella e Berger, seção 11.3.2),",
          "e os erros-padrão convencional e robustos (HC₁, HC₂, HC₃) convergem para o mesmo alvo."
        ),
        paste(
          "All Gauss-Markov assumptions SLR.1–SLR.5 hold: OLS is BLUE (Casella & Berger, section 11.3.2),",
          "and conventional and robust standard errors (HC₁, HC₂, HC₃) converge to the same target."
        )
      )
    )
  )
}

# Parâmetros populacionais exatos da projeção linear MMSE da CEF para cada cenário
parametros_pop_cef <- function(cenario) {
  if (identical(cenario, "cef_concava")) {
    # X ~ U(1, 10), m(x) = 6 + 14 * ln(x)
    ex <- 5.5
    vx <- 81 / 12
    em <- stats::integrate(\(x) (6 + 14 * log(x)) / 9, lower = 1, upper = 10)$value
    exm <- stats::integrate(\(x) x * (6 + 14 * log(x)) / 9, lower = 1, upper = 10)$value
    beta_pop <- (exm - ex * em) / vx
    alpha_pop <- em - beta_pop * ex
    list(alpha_pop = alpha_pop, beta_pop = beta_pop, cef_fn = \(x) 6 + 14 * log(x))
  } else {
    list(alpha_pop = 10, beta_pop = 2.0, cef_fn = \(x) 10 + 2.0 * x)
  }
}

gerar_base_alem <- function(n_max = 250L) {
  list(
    u_unif = stats::runif(n_max, min = 1, max = 10),
    z_ln = stats::rnorm(n_max),
    z_e = stats::rnorm(n_max),
    z_a = stats::rnorm(n_max),
    z_d = stats::rnorm(n_max)
  )
}

montar_amostra_alem <- function(base_alem, cenario = "funil_heteroced", n = 60L, escala_erro = 5, alpha = 0.05) {
  n <- max(15L, min(as.integer(n), length(base_alem$u_unif)))
  pop <- parametros_pop_cef(cenario)

  x <- if (identical(cenario, "alavancagem_assimetrica")) {
    1 + pmin(exp(0.85 * base_alem$z_ln[seq_len(n)]), 14)
  } else {
    base_alem$u_unif[seq_len(n)]
  }
  z <- base_alem$z_e[seq_len(n)]

  e <- if (identical(cenario, "funil_heteroced")) {
    z * (0.06 * escala_erro * (0.25 + 0.08 * (x - 1)^2.4))
  } else {
    z * escala_erro
  }

  y <- pop$cef_fn(x) + e
  df <- data.frame(x = x, y = y, stringsAsFactors = FALSE)
  reg <- calcular_mqo_completo(df, alpha = alpha, beta0_h0 = pop$beta_pop)

  x_grade <- seq(min(x), max(x), length.out = 120L)
  curva_cef <- data.frame(
    x = x_grade,
    cef = pop$cef_fn(x_grade),
    proj_pop = pop$alpha_pop + pop$beta_pop * x_grade,
    mqo_amostra = reg$alpha_hat + reg$beta_hat * x_grade,
    stringsAsFactors = FALSE
  )

  list(reg = reg, pop = pop, curva_cef = curva_cef, cenario = cenario)
}

# Simulação Monte Carlo 100% matricial (sem laços) para cobertura empírica de OLS vs. HC0–HC3
simular_cobertura_hc <- function(cenario = "funil_heteroced", n = 45L, escala_erro = 5,
                                 k_rep = 1000L, alpha = 0.05) {
  n <- as.integer(n)
  k_rep <- as.integer(k_rep)
  pop <- parametros_pop_cef(cenario)

  mat_x <- if (identical(cenario, "alavancagem_assimetrica")) {
    matrix(1 + pmin(exp(0.85 * stats::rnorm(n * k_rep)), 14), nrow = n, ncol = k_rep)
  } else {
    matrix(stats::runif(n * k_rep, min = 1, max = 10), nrow = n, ncol = k_rep)
  }

  mat_z <- matrix(stats::rnorm(n * k_rep), nrow = n, ncol = k_rep)
  mat_e <- if (identical(cenario, "funil_heteroced")) {
    mat_z * (0.06 * escala_erro * (0.25 + 0.08 * (mat_x - 1)^2.4))
  } else {
    mat_z * escala_erro
  }
  mat_y <- pop$cef_fn(mat_x) + mat_e

  xb <- colMeans(mat_x)
  yb <- colMeans(mat_y)
  xc <- mat_x - rep(xb, each = n)
  yc <- mat_y - rep(yb, each = n)
  sxx <- colSums(xc^2)

  b1 <- colSums(xc * yc) / sxx
  u <- yc - xc * rep(b1, each = n)
  u2 <- u^2
  xc2 <- xc^2
  h <- 1 / n + xc2 / rep(sxx, each = n)
  um_menos_h <- pmax(1 - h, 1e-12)

  ep_ols <- sqrt((colSums(u2) / (n - 2L)) / sxx)
  ep_hc0 <- sqrt(colSums(xc2 * u2) / (sxx^2))
  ep_hc1 <- sqrt((n / (n - 2L)) * colSums(xc2 * u2) / (sxx^2))
  ep_hc2 <- sqrt(colSums(xc2 * (u2 / um_menos_h)) / (sxx^2))
  ep_hc3 <- sqrt(colSums(xc2 * (u2 / (um_menos_h^2))) / (sxx^2))
  ep_max <- pmax(ep_ols, ep_hc2)

  dp_verdadeiro <- stats::sd(b1)
  t_crit <- stats::qt(1 - alpha / 2, df = n - 2L)
  erro_abs <- abs(b1 - pop$beta_pop)

  lista_eps <- list(
    ols = ep_ols,
    hc0 = ep_hc0,
    hc1 = ep_hc1,
    hc2 = ep_hc2,
    hc3 = ep_hc3,
    max_ap = ep_max
  )

  nomes_met <- c(
    tr("MQO clássico (homocedástico)", "Classic OLS (homoscedastic)"),
    tr("White HC₀ (assintótico)", "White HC₀ (asymptotic)"),
    tr("MacKinnon-White HC₁ (n / [n − 2])", "MacKinnon-White HC₁ (n / [n − 2])"),
    tr("MacKinnon-White HC₂ (1 − hᵢᵢ)", "MacKinnon-White HC₂ (1 − hᵢᵢ)"),
    tr("MacKinnon-White HC₃ ((1 − hᵢᵢ)²)", "MacKinnon-White HC₃ ((1 − hᵢᵢ)²)"),
    tr("Regra A&P: máx(HC₂, MQO)", "A&P rule: max(HC₂, OLS)")
  )

  coberturas <- purrr::map_dbl(lista_eps, \(ep) mean(erro_abs <= t_crit * ep))
  eps_medios <- purrr::map_dbl(lista_eps, mean)

  list(
    beta_pop = pop$beta_pop,
    media_b1 = mean(b1),
    dp_b1 = dp_verdadeiro,
    k_rep = k_rep,
    n = n,
    alpha = alpha,
    tabela = data.frame(
      codigo = names(lista_eps),
      metodo = nomes_met,
      ep_medio = eps_medios,
      razao_dp = eps_medios / dp_verdadeiro,
      cobertura = coberturas,
      rejeicao = 1 - coberturas,
      stringsAsFactors = FALSE
    )
  )
}

# Simulador estrutural de Viés de Variável Omitida (OVB, A&P eq. 3.2.11) e Erro nas Variáveis (EIV, C&B seção 12.2)
calcular_ovb_eiv <- function(base_alem, modo_vies = c("ovb", "eiv"), n = 120L,
                             rho_causal = 1.5, gamma_omit = -2.2, delta_ax = 0.8, sigma_delta = 1.6) {
  modo_vies <- match.arg(modo_vies)
  n <- max(20L, min(as.integer(n), length(base_alem$u_unif)))
  xi <- (base_alem$u_unif[seq_len(n)] - 5.5)
  eps <- 2.2 * base_alem$z_e[seq_len(n)]

  if (identical(modo_vies, "ovb")) {
    # A_i = delta_ax * X_i + v_i; Y_i = 10 + rho * X_i + gamma * A_i + eps_i
    a_omit <- delta_ax * xi + 1.5 * base_alem$z_a[seq_len(n)]
    y <- 10 + rho_causal * xi + gamma_omit * a_omit + eps
    fit_curto <- stats::lm(y ~ xi)
    fit_longo <- stats::lm(y ~ xi + a_omit)
    fit_aux <- stats::lm(a_omit ~ xi)

    b_curto <- unname(stats::coef(fit_curto)[2L])
    b_longo <- unname(stats::coef(fit_longo)["xi"])
    g_longo <- unname(stats::coef(fit_longo)["a_omit"])
    d_amostral <- unname(stats::coef(fit_aux)[2L])
    vies_pop <- gamma_omit * delta_ax

    # Três faixas de A para mostrar controle estatístico visual (Agresti e Finlay, seção 10.2, Fig. 10.1)
    cortes_a <- stats::quantile(a_omit, probs = c(0, 1 / 3, 2 / 3, 1), type = 5, names = FALSE)
    cortes_a[1L] <- cortes_a[1L] - 1e-6
    cortes_a[4L] <- cortes_a[4L] + 1e-6
    rot_faixas <- tr(c("A baixo", "A médio", "A alto"), c("Low A", "Medium A", "High A"))
    faixa_a <- cut(a_omit, breaks = cortes_a, labels = rot_faixas, include.lowest = TRUE)

    list(
      modo = "ovb",
      df = data.frame(x = xi, y = y, auxiliar = a_omit, grupo = faixa_a, stringsAsFactors = FALSE),
      alvo_verdadeiro = rho_causal,
      beta_curto = b_curto,
      alpha_curto = unname(stats::coef(fit_curto)[1L]),
      beta_corrigido = b_longo,
      alpha_corrigido = unname(stats::coef(fit_longo)[1L]),
      gamma_hat = g_longo,
      delta_hat = d_amostral,
      identidade_ovb = limpar_zero(b_curto - (b_longo + g_longo * d_amostral)),
      alvo_plim_curto = rho_causal + vies_pop,
      vies_teorico = vies_pop
    )
  } else {
    # EIV estrutural: X_i = xi_i + delta_i, Y_i = 10 + beta * xi_i + eps_i (Casella e Berger, eqs. 12.2.6, 12.2.16 e 12.6.2)
    delta <- sigma_delta * base_alem$z_d[seq_len(n)]
    x_obs <- xi + delta
    y <- 10 + rho_causal * xi + eps

    fit_obs <- stats::lm(y ~ x_obs)
    fit_lat <- stats::lm(y ~ xi)
    var_xi_pop <- 81 / 12
    fator_aten <- var_xi_pop / (var_xi_pop + sigma_delta^2)

    # MLE de EIV com razão conhecida lambda = sigma_delta^2 / sigma_eps^2 (eq. 12.2.16)
    lambda_eiv <- (sigma_delta^2) / (2.2^2)
    sxx <- sum((x_obs - mean(x_obs))^2)
    syy <- sum((y - mean(y))^2)
    sxy <- sum((x_obs - mean(x_obs)) * (y - mean(y)))
    b_eiv <- if (lambda_eiv > 1e-10 && abs(sxy) > 1e-10) {
      (-(sxx - lambda_eiv * syy) + sqrt((sxx - lambda_eiv * syy)^2 + 4 * lambda_eiv * (sxy^2))) / (2 * lambda_eiv * sxy)
    } else {
      sxy / sxx
    }
    a_eiv <- mean(y) - b_eiv * mean(x_obs)

    list(
      modo = "eiv",
      df = data.frame(x = x_obs, y = y, xi = xi, stringsAsFactors = FALSE),
      alvo_verdadeiro = rho_causal,
      beta_curto = unname(stats::coef(fit_obs)[2L]),
      alpha_curto = unname(stats::coef(fit_obs)[1L]),
      beta_corrigido = b_eiv,
      alpha_corrigido = a_eiv,
      beta_latente = unname(stats::coef(fit_lat)[2L]),
      fator_atenuacao = fator_aten,
      alvo_plim_curto = rho_causal * fator_aten,
      lambda_eiv = lambda_eiv
    )
  }
}

# Textos "Entenda" e "Cuidados" (revisados com humanizer -> thiago-voice, pt e en alinhados)
texto_mqo_reg <- function() {
  shiny::tagList(
    shiny::p(tr(
      paste(
        "Em fenômenos empíricos, duas unidades com o mesmo valor de X raramente exibem o mesmo Y. Por isso,",
        "Morettin e Bussab (2010, seção 16.1, eqs. 16.3–16.6), Agresti e Finlay (2009, seção 9.3, pp. 265–268) e",
        "Wooldridge (2013, seção 2.1, eqs. 2.1–2.8) formulam o modelo probabilístico para a esperança condicional",
        "E(Y | X = x) = α + βx: o intercepto α representa a média esperada em X = 0, enquanto a inclinação β mede a",
        "variação esperada de Y por unidade adicional de X. Os estimadores de mínimos quadrados ordinários (MQO)",
        "β̂ = Sₓᵧ / Sₓₓ e α̂ = ȳ − β̂x̄ minimizam a soma dos quadrados dos resíduos verticais SQRes = Σ(yᵢ − ŷᵢ)² e",
        "satisfazem três propriedades algébricas em qualquer amostra (Wooldridge, seção 2.3, eqs. 2.30–2.31): os",
        "resíduos somam zero (Σêᵢ = 0), são ortogonais ao regressor (Σxᵢêᵢ = 0) e obrigam a reta ajustada a passar",
        "pelo centro de gravidade (x̄, ȳ)."
      ),
      paste(
        "In empirical settings, two units sharing the same value of X rarely exhibit the same Y. Accordingly,",
        "Morettin and Bussab (2010, section 16.1, eqs. 16.3–16.6), Agresti and Finlay (2009, section 9.3, pp. 265–268)",
        "and Wooldridge (2013, section 2.1, eqs. 2.1–2.8) specify the probabilistic model for the conditional mean",
        "E(Y | X = x) = α + βx: the intercept α represents the expected mean at X = 0, whereas the slope β measures the",
        "expected change in Y per one-unit increase in X. The ordinary least squares (OLS) estimators",
        "β̂ = Sₓᵧ / Sₓₓ and α̂ = ȳ − β̂x̄ minimize the vertical residual sum of squares SSRes = Σ(yᵢ − ŷᵢ)² and",
        "satisfy three algebraic properties in every sample (Wooldridge, section 2.3, eqs. 2.30–2.31): residuals",
        "sum to zero (Σêᵢ = 0), are orthogonal to the regressor (Σxᵢêᵢ = 0) and force the fitted line through",
        "the sample center of gravity (x̄, ȳ)."
      )
    )),
    shiny::p(tr(
      paste(
        "A ortogonalidade entre valores ajustados e resíduos particiona a variabilidade total em SQTot = SQReg + SQRes",
        "(Morettin e Bussab, seção 16.3.2, eq. 16.30; Casella e Berger, 2002, seção 11.3.4, eq. 11.3.36). Agresti e",
        "Finlay (seção 9.4, pp. 273–275) interpretam R² = (SQTot − SQRes) / SQTot como redução proporcional do erro",
        "quadrático ao substituir a predição constante ȳ (Regra 1) pela reta ŷᵢ (Regra 2), além de destacar que a",
        "correlação de Pearson r = (Sₓ / Sᵧ)β̂ equivale à inclinação padronizada: um acréscimo de 1 desvio padrão em X",
        "associa-se a r desvios padrão em ŷ, produzindo a regressão à média observada por Galton (1886) sempre que |r| < 1.",
        "De forma complementar, o desvio padrão residual Sₑ = √[SQRes / (n − 2)] estima a dispersão condicional em torno",
        "da reta (descontando p = 2 parâmetros estimados), ao passo que Sᵧ = √[SQTot / (n − 1)] mede a dispersão marginal."
      ),
      paste(
        "Orthogonality between fitted values and residuals partitions total variability into SSTot = SSReg + SSRes",
        "(Morettin & Bussab, section 16.3.2, eq. 16.30; Casella & Berger, 2002, section 11.3.4, eq. 11.3.36). Agresti and",
        "Finlay (section 9.4, pp. 273–275) interpret R² = (SSTot − SSRes) / SSTot as the proportional reduction in squared",
        "prediction error when replacing the constant predictor ȳ (Rule 1) with the line ŷᵢ (Rule 2), while showing that",
        "Pearson's correlation r = (Sₓ / Sᵧ)β̂ equals the standardized slope: a 1-SD increase in X is associated with r SDs",
        "in ŷ, generating the regression toward the mean documented by Galton (1886) whenever |r| < 1.",
        "Complementarily, the residual standard deviation Sₑ = √[SSRes / (n − 2)] estimates conditional spread around",
        "the line (deducting p = 2 estimated parameters), whereas Sᵧ = √[SSTot / (n − 1)] measures marginal spread."
      )
    )),
    shiny::p(class = "mb-0", tr(
      paste(
        "Experimente: clique em \"Igualar à média ȳ\" para ver o erro da Regra 1 (SQTot) e depois em \"Igualar ao MQO\"",
        "para confirmar que qualquer deslocamento manual de a ou b eleva a soma de quadrados acima de SQRes. Em seguida,",
        "selecione a Tabela 11.3.1 de Casella e Berger com a comparação \"Regressão inversa de X em Y\" para visualizar",
        "por que minimizar distâncias horizontais gera outra reta (com produto das inclinações igual a r²)."
      ),
      paste(
        "Try this: click \"Match mean ȳ\" to inspect Rule 1's error (SSTot) and then \"Match OLS\" to confirm that any",
        "manual shift in a or b raises the sum of squares above SSRes. Next, select Casella and Berger's Table 11.3.1",
        "with \"Inverse X-on-Y regression\" to see why minimizing horizontal distances produces a distinct line",
        "(whose slope product equals r²)."
      )
    ))
  )
}

cuidados_mqo_reg <- function() {
  list_pt <- list(
    "Convenções de notação e siglas" = paste(
      "Morettin e Bussab usam α̂, β̂, SQReg/SQRes e Sₑ; Agresti e Finlay usam a, b, SSE (resíduo) e s (alertando na p. 281",
      "que o rótulo \"Std. Error of the Estimate\" do SPSS designa s, e não o erro-padrão de um estimador); Wooldridge",
      "usa β̂₀, β̂₁, σ̂ (SER) e inverte as siglas em inglês: em Wooldridge (eqs. 2.34–2.35), SSE é a soma explicada e SSR",
      "é a residual."
    ),
    "Restrição de amplitude em X" = paste(
      "Agresti e Finlay (seção 9.6, pp. 285–286, Fig. 9.18) mostram que amostrar uma faixa estreita de X derruba |r| e R²",
      "(de 0,71 para 0,33 no exemplo do livro) sem enviesar a inclinação β̂. Por outro lado, mudar a unidade de X ou de Y",
      "reescala β̂ sem alterar R² (Wooldridge, seção 2.4)."
    ),
    "Reta pela origem e R² negativo" = paste(
      "Forçar α = 0 (ŷ = β̃x, com β̃ = Σxᵢyᵢ / Σxᵢ²; Morettin e Bussab, seção 16.6.1; Wooldridge, seção 2.6, eqs. 2.66–2.68)",
      "enviesa a inclinação se o intercepto verdadeiro não for nulo. Além disso, o R² não centralizado reportado por",
      "softwares usa Σyᵢ² no denominador e não pode ser comparado ao R² com intercepto; já o R² centralizado 1 − SQRes₀/SQTot",
      "fica negativo quando a reta pela origem erra mais que a simples média ȳ."
    ),
    "Associação não estabelece causalidade" = paste(
      "Um R² elevado confirma aderência linear na amostra, mas não identifica efeito causal ceteris paribus nem autoriza",
      "interpretar α̂ quando X = 0 está fora do domínio substantivo do fenômeno."
    )
  )
  list_en <- list(
    "Notation and acronym conventions" = paste(
      "Morettin and Bussab write α̂, β̂, SQReg/SQRes and Sₑ; Agresti and Finlay write a, b, SSE (residual) and s (warning on",
      "p. 281 that SPSS's \"Std. Error of the Estimate\" is the conditional SD s, not a parameter's standard error);",
      "Wooldridge writes β̂₀, β̂₁, σ̂ (SER) and swaps the English acronyms: in Wooldridge (eqs. 2.34–2.35), SSE is the",
      "Explained Sum of Squares and SSR is the Residual Sum of Squares."
    ),
    "Restriction of range on X" = paste(
      "Agresti and Finlay (section 9.6, pp. 285–286, Fig. 9.18) show that sampling a narrow slice of X sharply attenuates",
      "|r| and R² (from 0.71 to 0.33 in their example) without biasing the slope β̂. Conversely, rescaling the units of",
      "X or Y rescales β̂ while leaving R² invariant (Wooldridge, section 2.4)."
    ),
    "Regression through the origin and negative R²" = paste(
      "Forcing α = 0 (ŷ = β̃x, with β̃ = Σxᵢyᵢ / Σxᵢ²; Morettin & Bussab, section 16.6.1; Wooldridge, section 2.6, eqs. 2.66–2.68)",
      "biases the slope whenever the true intercept differs from zero. Moreover, the uncentered R² reported by software",
      "divides by Σyᵢ² and is not comparable to an intercept model's R²; the centered R² = 1 − SSRes₀/SSTot turns negative",
      "whenever the origin-forced line predicts worse than the sample mean ȳ."
    ),
    "Association does not establish causality" = paste(
      "A high R² confirms tight linear fit in the sample, yet it neither identifies a ceteris paribus causal effect nor",
      "justifies interpreting α̂ when X = 0 lies outside the phenomenon's meaningful range."
    )
  )
  tr(list_pt, list_en)
}

texto_inferencia_reg <- function() {
  shiny::tagList(
    shiny::p(tr(
      paste(
        "O ajuste algébrico de mínimos quadrados não exige modelo probabilístico, mas testar hipóteses e construir",
        "intervalos pede suposições sobre o processo gerador (Casella e Berger, 2002, seções 11.3.1–11.3.4). Sob média",
        "condicional zero E(e | X) = 0, variância constante Var(e | X) = σₑ² e erros não correlacionados, o Teorema de",
        "Gauss-Markov garante que α̂ e β̂ são os melhores estimadores lineares não viesados (BLUE), com",
        "Var(β̂) = σₑ² / Sₓₓ e Cov(ȳ, β̂) = 0 (Morettin e Bussab, 2010, Proposições 16.1–16.2 e Prob. 16.33; Wooldridge,",
        "2013, Teo. 2.2 para as variâncias e Teo. 3.4 para Gauss-Markov). Acrescentando normalidade condicional Yᵢ | xᵢ ~ N(α + βxᵢ, σₑ²), (n − 2)Sₑ² / σₑ² segue",
        "χ²(n − 2) independentemente de (α̂, β̂) (Casella e Berger, Teo. 11.3.3), de modo que t = (β̂ − β₀) / [Sₑ / √Sₓₓ]",
        "tem distribuição exata t(n − 2). Para H₀: β = 0, vale F = t² = QMReg / Sₑ² ~ F(1, n − 2) (eq. 16.54) e a",
        "identidade exata com o teste da correlação t = r√(n − 2) / √(1 − r²) (Agresti e Finlay, 2009, seção 9.5, p. 282)."
      ),
      paste(
        "Algebraic least-squares fitting requires no probability model, yet hypothesis tests and intervals depend on",
        "assumptions about the data-generating process (Casella & Berger, 2002, sections 11.3.1–11.3.4). Under zero",
        "conditional mean E(e | X) = 0, constant variance Var(e | X) = σₑ² and uncorrelated errors, the Gauss-Markov",
        "Theorem establishes that α̂ and β̂ are the Best Linear Unbiased Estimators (BLUE), with Var(β̂) = σₑ² / Sₓₓ and",
        "Cov(ȳ, β̂) = 0 (Morettin & Bussab, 2010, Propositions 16.1–16.2 and Prob. 16.33; Wooldridge, 2013, Thm. 2.2 for the variances and Thm. 3.4 for Gauss-Markov).",
        "Adding conditional normality Yᵢ | xᵢ ~ N(α + βxᵢ, σₑ²) makes (n − 2)Sₑ² / σₑ² ~ χ²(n − 2) independent of (α̂, β̂)",
        "(Casella & Berger, Thm. 11.3.3), so t = (β̂ − β₀) / [Sₑ / √Sₓₓ] follows t(n − 2) exactly. For H₀: β = 0,",
        "F = t² = MSReg / Sₑ² ~ F(1, n − 2) (eq. 16.54), coinciding identically with the correlation test",
        "t = r√(n − 2) / √(1 − r²) (Agresti & Finlay, 2009, section 9.5, p. 282)."
      )
    )),
    shiny::p(tr(
      paste(
        "Em um ponto especificado X = z, a estimativa pontual ŷ(z) = α̂ + β̂z serve tanto para a média da subpopulação",
        "μ(z) = E(Y | X = z) quanto para uma futura observação individual Y₀, mas as incertezas diferem estruturalmente",
        "(Morettin e Bussab, seção 16.4.4, eqs. 16.57 e 16.59; Casella e Berger, seção 11.3.5, Def. 11.3.5): o IC de μ(z)",
        "usa Sₑ√[1/n + (z − x̄)² / Sₓₓ], ao passo que o intervalo de predição soma a variância individual σₑ² do novo erro",
        "e passa a Sₑ√[1 + 1/n + (z − x̄)² / Sₓₓ]. Ambos atingem largura mínima em z = x̄ e abrem-se em hipérbole conforme",
        "z se afasta do centro dos dados. Quando se deseja cobrir toda a reta simultaneamente para qualquer z, Casella e",
        "Berger (seção 11.3.6, Teo. 11.3.6) substituem o quantil t pontual pelo multiplicador de Scheffé",
        "M_α = √[2·F(2, n − 2; α)], que supera Bonferroni em eficiência assim que o número m de pontos avaliados cresce."
      ),
      paste(
        "At a target point X = z, the point prediction ŷ(z) = α̂ + β̂z serves both for the subpopulation mean",
        "μ(z) = E(Y | X = z) and for an unobserved future outcome Y₀, yet their uncertainties differ structurally",
        "(Morettin & Bussab, section 16.4.4, eqs. 16.57 and 16.59; Casella & Berger, section 11.3.5, Def. 11.3.5): the CI",
        "for μ(z) uses Sₑ√[1/n + (z − x̄)² / Sₓₓ], whereas the prediction interval adds the future error variance σₑ²,",
        "yielding Sₑ√[1 + 1/n + (z − x̄)² / Sₓₓ]. Both achieve minimum width at z = x̄ and widen hyperbolically as z",
        "moves away from the sample mean. When simultaneous coverage of the entire regression line across all z is required,",
        "Casella and Berger (section 11.3.6, Thm. 11.3.6) replace the pointwise t quantile with Scheffé's multiplier",
        "M_α = √[2·F(2, n − 2; α)], which becomes narrower than Bonferroni as soon as the number m of target points grows."
      )
    )),
    shiny::p(class = "mb-0", tr(
      paste(
        "Experimente: no preset de calibração (Prob. 16.25), alterne β₀ entre 0 e 1 para ver por que F significativo não",
        "basta quando a hipótese científica é β = 1. Depois, ative \"Bandas simultâneas (Scheffé vs. Bonferroni)\" e aumente",
        "m até ultrapassar o ponto de cruzamento em que Bonferroni fica mais largo que a banda global de Scheffé."
      ),
      paste(
        "Try this: in the calibration preset (Prob. 16.25), toggle β₀ between 0 and 1 to see why a significant F statistic",
        "is insufficient when the substantive null is β = 1. Next, switch to \"Simultaneous bands (Scheffé vs. Bonferroni)\"",
        "and raise m past the crossover point where Bonferroni becomes wider than Scheffé's whole-line band."
      )
    ))
  )
}

cuidados_inferencia_reg <- function() {
  list_pt <- list(
    "Perigo da extrapolação fora de [mín X; máx X]" = paste(
      "Morettin e Bussab (Prob. 16.16c, p. 484), Agresti e Finlay (seção 9.6, p. 284) e Casella e Berger (seção 11.3.6)",
      "convergem no alerta: as fórmulas hiperbólicas supõem que a relação continua perfeitamente linear fora da amostra,",
      "hipótese impossível de verificar onde não há dados observados."
    ),
    "Precisão depende de Sₓₓ, não apenas de n" = paste(
      "Como EP(β̂) = Sₑ / √Sₓₓ, espalhar X reduz a variância da inclinação. Casella e Berger (seção 11.3.2, Ex. 11.26)",
      "notam que concentrar metade dos pontos em cada extremo maximizaria Sₓₓ, mas impediria diagnosticar qualquer curvatura",
      "intermediária."
    ),
    "Significância estatística vs. magnitude prática" = paste(
      "Em amostras grandes, inclinações sem importância prática produzem estatísticas t altas (Wooldridge, seção 4.2).",
      "Avalie o intervalo de confiança para uma variação substantiva Δx, multiplicando os extremos por Δx, como Agresti e",
      "Finlay fazem no Ex. 9.11 com +100 pés quadrados."
    )
  )
  list_en <- list(
    "Danger of extrapolating beyond [min X, max X]" = paste(
      "Morettin and Bussab (Prob. 16.16c, p. 484), Agresti and Finlay (section 9.6, p. 284) and Casella and Berger",
      "(section 11.3.6) issue the same warning: hyperbolic band formulas assume linearity holds unchanged outside the",
      "observed range, an unverifiable assumption where no data exist."
    ),
    "Precision depends on Sₓₓ, not n alone" = paste(
      "Because SE(β̂) = Sₑ / √Sₓₓ, wider spread in X lowers slope variance. Casella and Berger (section 11.3.2, Ex. 11.26)",
      "note that placing half the sample at each endpoint maximizes Sₓₓ, yet makes it impossible to detect curvature",
      "in between."
    ),
    "Statistical vs. practical significance" = paste(
      "In large samples, substantively tiny slopes yield large t statistics (Wooldridge, section 4.2). Evaluate the",
      "confidence interval for a meaningful change Δx by multiplying its endpoints by Δx, as Agresti and Finlay do in",
      "Ex. 9.11 with +100 square feet."
    )
  )
  tr(list_pt, list_en)
}

texto_residuos_reg <- function() {
  shiny::tagList(
    shiny::p(tr(
      paste(
        "Como o R² e o teste F podem parecer convincentes mesmo sob forma funcional incorreta, Morettin e Bussab (2010,",
        "seção 16.5, pp. 467–471) e Agresti e Finlay (2009, seção 14.2, pp. 448–455) tratam a inspeção de resíduos como",
        "etapa obrigatória após o ajuste. Embora os erros verdadeiros eᵢ tenham variância constante σₑ² sob o modelo",
        "clássico, os resíduos amostrais têm variância Var(êᵢ) = σₑ²(1 − hᵢᵢ), menor nos pontos de maior alavancagem",
        "hᵢᵢ = 1/n + (xᵢ − x̄)² / Sₓₓ (média p/n = 2/n). Por essa razão, além do resíduo padronizado ẑᵢ = êᵢ / Sₑ",
        "(eq. 16.61), convém examinar o resíduo estudentizado r̂ᵢ = êᵢ / [Sₑ√(1 − hᵢᵢ)] (eq. 16.62) contra os valores",
        "ajustados ŷᵢ e no gráfico Q-Q normal com quantis empíricos pᵢ = (i − 0,5) / n: arcos em U apontam não linearidade,",
        "enquanto aberturas em funil indicam heterocedasticidade."
      ),
      paste(
        "Because R² and the F test can look convincing even under a misspecified functional form, Morettin and Bussab",
        "(2010, section 16.5, pp. 467–471) and Agresti and Finlay (2009, section 14.2, pp. 448–455) treat residual",
        "inspection as a mandatory post-estimation step. Even when the true errors eᵢ have constant variance σₑ²,",
        "sample residuals have variance Var(êᵢ) = σₑ²(1 − hᵢᵢ), shrinking at high-leverage points",
        "hᵢᵢ = 1/n + (xᵢ − x̄)² / Sₓₓ (whose sample average is p/n = 2/n). Consequently, alongside standardized residuals",
        "ẑᵢ = êᵢ / Sₑ (eq. 16.61), one should plot studentized residuals r̂ᵢ = êᵢ / [Sₑ√(1 − hᵢᵢ)] (eq. 16.62) against",
        "fitted values ŷᵢ and on a normal Q-Q plot with pᵢ = (i − 0.5) / n: U-shaped arcs signal non-linearity, whereas",
        "fan-shaped funnels indicate heteroscedasticity."
      )
    )),
    shiny::p(tr(
      paste(
        "Diante de curvatura monotônica ou assimetria positiva, Wooldridge (2013, seção 2.4, Tabela 2.3) e Morettin e",
        "Bussab (seção 16.6.2, eqs. 16.71–16.75) recorrem a transformações logarítmicas — distinguindo semielasticidades",
        "no modelo log-nível (100·β₁) de elasticidades constantes no log-log (β₁). Já diante de pontos discrepantes,",
        "Agresti e Finlay (seção 14.2, pp. 452–455) mostram que a influência sobre a reta nasce da combinação entre",
        "resíduo grande (|r̂ᵢ| > 3) e alavancagem elevada (hᵢᵢ > 3p/n = 6/n), sintetizada na distância de Cook (Cook, 1977).",
        "Como o MQO tem ponto de ruptura de 0%, Morettin e Bussab (seção 16.7) propõem a reta resistente de três grupos",
        "de medianas (Hoaglin, Mosteller e Tukey, 1983), enquanto Casella e Berger (2002, seção 12.4) contrastam o desvio",
        "absoluto mínimo (LAD, ruptura de 50%, mas ARE de 64% na normal) com o M-estimador de Huber (Huber, 1964, eq. 12.4.6,",
        "k = 1,5·σ̂), que não colapsa diante de erros grosseiros e quase não perde eficiência sob normalidade (0,98 na",
        "simulação do Ex. 12.4.5; cerca de 0,96 assintoticamente com k = 1,5)."
      ),
      paste(
        "Facing monotonic curvature or right skewness, Wooldridge (2013, section 2.4, Table 2.3) and Morettin and Bussab",
        "(section 16.6.2, eqs. 16.71–16.75) apply logarithmic transformations — distinguishing semi-elasticities in",
        "log-level models (100·β₁) from constant elasticities in log-log models (β₁). Facing aberrant observations,",
        "Agresti and Finlay (section 14.2, pp. 452–455) show that influence stems from combining a large residual",
        "(|r̂ᵢ| > 3) with high leverage (hᵢᵢ > 3p/n = 6/n), summarized by Cook's distance (Cook, 1977). Because OLS has a",
        "0% breakdown point, Morettin and Bussab (section 16.7) introduce the three-group median resistant line (Hoaglin,",
        "Mosteller & Tukey, 1983), while Casella and Berger (2002, section 12.4) contrast least absolute deviations (LAD,",
        "50% breakdown but 64% normal ARE) with Huber's M-estimator (Huber, 1964, eq. 12.4.6, k = 1.5·σ̂), which does not",
        "collapse under gross outliers and loses little efficiency under normality (0.98 in the Ex. 12.4.5 simulation;",
        "about 0.96 asymptotically with k = 1.5)."
      )
    )),
    shiny::p(class = "mb-0", tr(
      paste(
        "Experimente: carregue os potoroos com erro de digitação (O₂ = 18 → 10), alterne para \"Alavancagem e Cook\" para",
        "identificar o animal 15 e depois marque \"Mostrar retas resistentes e robustas\" na visão de dispersão. Em seguida,",
        "abra a inflação de 1961–1979 (Ex. 16.10) e troque Nível-nível por Log-nível."
      ),
      paste(
        "Try this: load the potoroos dataset with the data-entry typo (O₂ = 18 → 10), switch to \"Leverage and Cook's D\"",
        "to pinpoint animal 15, and check \"Show resistant and robust lines\" in the scatter view. Next, open the",
        "1961–1979 inflation series (Ex. 16.10) and switch from Level-level to Log-level."
      )
    ))
  )
}

cuidados_residuos_reg <- function() {
  list_pt <- list(
    "Ponto influente não se apaga no escuro" = paste(
      "Morettin e Bussab (seção 16.5, p. 469) e Agresti e Finlay (seções 9.2 e 14.2) distinguem erro de registro (como o",
      "O₂ = 10 dos potoroos) de observação genuinamente distinta (como Washington, D.C., que dobra a inclinação de",
      "homicídios × pobreza de 0,58 para 1,32 no Ex. 9.4): investigue a origem e reporte o ajuste com e sem o ponto."
    ),
    "Desigualdade de Jensen em modelos em log(Y)" = paste(
      "Agresti e Finlay (seção 14.6, p. 472) e Wooldridge (seção 8.4, eq. 8.40) lembram que ajustar ln(Y) por MQO estima",
      "E[ln(Y) | X], e não ln(E[Y | X]): exponenciar exp(ŷ*) subestima E[Y | X] (sob erro normal homocedástico, falta o",
      "fator exp(σ²/2)). Além disso, o R² da escala logarítmica não é diretamente comparável ao R² em nível."
    ),
    "Alavancagem alta sem resíduo alto" = paste(
      "Um ponto com X distante de x̄ tem hᵢᵢ elevado, mas se cair sobre a tendência dos demais terá resíduo pequeno e",
      "distância de Cook baixa (Agresti e Finlay, Ex. 14.4, p. 454, caso de West Virginia), ajudando a reduzir EP(β̂)."
    ),
    "Independência temporal" = paste(
      "Em séries cronológicas (como inflação ou cotações do Ex. 16.12), resíduos vizinhos costumam apresentar",
      "autocorrelação, invalidando os erros-padrão de corte transversal (Agresti e Finlay, seção 14.2, pp. 451–452;",
      "Wooldridge, cap. 12)."
    )
  )
  list_en <- list(
    "Do not drop influential points blindly" = paste(
      "Morettin and Bussab (section 16.5, p. 469) and Agresti and Finlay (sections 9.2 and 14.2) distinguish recording",
      "errors (like O₂ = 10 in the potoroos table) from genuinely distinct cases (like Washington, D.C., which doubles",
      "the murder × poverty slope from 0.58 to 1.32 in Ex. 9.4): investigate the source and report fits with and without it."
    ),
    "Jensen's inequality in log(Y) regressions" = paste(
      "Agresti and Finlay (section 14.6, p. 472) and Wooldridge (section 8.4, eq. 8.40) note that OLS on ln(Y) estimates",
      "E[ln(Y) | X] rather than ln(E[Y | X]): exponentiating exp(ŷ*) underpredicts E[Y | X] (missing the exp(σ²/2) factor",
      "under normal homoscedastic errors). Likewise, R² on the log scale is not directly comparable to level-scale R²."
    ),
    "High leverage without a large residual" = paste(
      "An observation far from x̄ carries large hᵢᵢ, yet if it lies near the overall trend it has a small residual and",
      "low Cook's distance (Agresti & Finlay, Ex. 14.4, p. 454, West Virginia), actually improving slope precision."
    ),
    "Serial correlation in time series" = paste(
      "In chronological data (such as inflation or stock prices in Ex. 16.12), adjacent residuals are typically",
      "autocorrelated, invalidating cross-sectional standard errors (Agresti & Finlay, section 14.2, pp. 451–452;",
      "Wooldridge, ch. 12)."
    )
  )
  tr(list_pt, list_en)
}

texto_alem_reg <- function() {
  shiny::tagList(
    shiny::p(tr(
      paste(
        "Por que a regressão linear continua útil mesmo quando a verdadeira função de esperança condicional E[Y | X] não",
        "é uma reta? Angrist e Pischke (2009, seção 3.1.2, Teorema 3.1.6) e White (1980b) demonstram que o vetor",
        "populacional de MQO resolve arg min E{(E[Y | X] − α − βX)²}: a reta estimada converge consistentemente para a",
        "melhor aproximação linear da CEF no sentido de erro quadrático médio mínimo. No entanto, pela decomposição",
        "E[(Y − α − βX)² | X] = Var(Y | X) + (E[Y | X] − α − βX)² (Angrist e Pischke, eq. 3.1.9), qualquer curvatura na",
        "CEF gera heterocedasticidade automática no resíduo de projeção, mesmo quando o ruído estrutural tem variância",
        "constante. Sob heterocedasticidade de forma desconhecida, Wooldridge (2013, seções 8.1–8.2, eqs. 8.2–8.5) mostra",
        "que β̂₁ permanece não viesado e consistente, mas deixa de ser BLUE e invalida o erro-padrão clássico mesmo com",
        "n grande, exigindo o estimador sanduíche de Eicker-Huber-White (Eicker, 1967; Huber, 1967; White, 1980a)."
      ),
      paste(
        "Why does linear regression remain useful even when the true conditional expectation function E[Y | X] is not a",
        "straight line? Angrist and Pischke (2009, section 3.1.2, Theorem 3.1.6) and White (1980b) prove that the",
        "population OLS vector solves arg min E{(E[Y | X] − α − βX)²}: the fitted line converges consistently to the",
        "minimum-mean-squared-error linear approximation to the CEF. However, by the identity",
        "E[(Y − α − βX)² | X] = Var(Y | X) + (E[Y | X] − α − βX)² (Angrist & Pischke, eq. 3.1.9), any curvature in the",
        "CEF automatically induces heteroscedasticity in the linear projection residual, even when structural noise is",
        "homoscedastic. Under heteroscedasticity of unknown form, Wooldridge (2013, sections 8.1–8.2, eqs. 8.2–8.5) shows",
        "that β̂₁ stays unbiased and consistent yet ceases to be BLUE, invalidating the classical standard error even in",
        "large samples and requiring the Eicker-Huber-White sandwich estimator (Eicker, 1967; Huber, 1967; White, 1980a)."
      )
    )),
    shiny::p(tr(
      paste(
        "Em amostras pequenas ou com pontos de alta alavancagem hᵢᵢ, contudo, E[êᵢ²] = σ²(1 − hᵢᵢ) torna o estimador HC₀",
        "viesado para baixo (Angrist e Pischke, seção 8.1, eqs. 8.1.4–8.1.8). MacKinnon e White (1985) corrigem essa",
        "compressão por graus de liberdade em HC₁, por (1 − hᵢᵢ) em HC₂ (não viesado sob homocedasticidade) e por",
        "(1 − hᵢᵢ)² em HC₃, enquanto Angrist e Pischke recomendam a regra prática máx(HC₂, MQO). Por fim, nem erro-padrão",
        "robusto nem n elevado corrigem falhas de identificação (SLR.4): se uma variável omitida A afeta Y (efeito γ) e",
        "correlaciona-se com X (inclinação δ_AX), a regressão curta converge para ρ + γ·δ_AX (fórmula de OVB, Angrist e",
        "Pischke, seção 3.2.2, eq. 3.2.11; Wooldridge, Ex. 2.12); e se X sofre erro clássico de medida X = ξ + δ, o MQO",
        "sofre viés de atenuação rumo a zero, β·σ_ξ² / (σ_ξ² + σ_δ²) (Casella e Berger, 2002, seção 12.2 e Miscellanea 12.6.2)."
      ),
      paste(
        "In small samples or designs with high-leverage points hᵢᵢ, however, E[êᵢ²] = σ²(1 − hᵢᵢ) biases HC₀ downward",
        "(Angrist & Pischke, section 8.1, eqs. 8.1.4–8.1.8). MacKinnon and White (1985) rescale squared residuals by",
        "degrees of freedom in HC₁, by (1 − hᵢᵢ) in HC₂ (unbiased under homoscedasticity) and by (1 − hᵢᵢ)² in HC₃,",
        "while Angrist and Pischke recommend the rule of thumb max(HC₂, OLS). Finally, neither robust standard errors nor",
        "large n fix identification failures (SLR.4): if an omitted confounder A affects Y (effect γ) and correlates with",
        "X (slope δ_AX), the short regression converges to ρ + γ·δ_AX (OVB formula, Angrist & Pischke, section 3.2.2,",
        "eq. 3.2.11; Wooldridge, Ex. 2.12); and if X carries classical measurement error X = ξ + δ, OLS suffers",
        "attenuation bias toward zero, β·σ_ξ² / (σ_ξ² + σ_δ²) (Casella & Berger, 2002, section 12.2 and Miscellanea 12.6.2)."
      )
    )),
    shiny::p(class = "mb-0", tr(
      paste(
        "Experimente: escolha \"CEF côncava\" e baixe a escala do erro para 1, para que Breusch-Pagan (Breusch e Pagan, 1979;",
        "Koenker, 1981) e, sobretudo, o teste especial de White (eq. 8.20) acusem a curvatura; com escala 5 o ruído a",
        "esconde. Depois passe para \"Cobertura Monte Carlo\" em \"X assimétrico\" com n = 25: HC₀ e HC₁ ficam bem abaixo",
        "de 95%, HC₂ melhora só em parte, e HC₃ e máx(HC₂, MQO) chegam perto da meta. Por último, abra \"OVB e erro de",
        "medida\": nos valores iniciais (ρ = 1,5, γ = −2,5, δ_AX = 0,8), a regressão curta converge para −0,5 e troca de sinal,",
        "o paradoxo de Simpson (Agresti e Finlay, Ex. 11.1); com γ positivo, o viés infla a inclinação sem invertê-la."
      ),
      paste(
        "Try this: select \"Concave CEF\" and lower the error spread scale to 1, so that Breusch-Pagan (Breusch & Pagan, 1979;",
        "Koenker, 1981) and, above all, the special White test (eq. 8.20) flag the curvature; at scale 5 the noise hides it.",
        "Then switch to \"Monte Carlo coverage\" under \"Skewed X\" at n = 25: HC₀ and HC₁ fall well below 95%, HC₂ helps",
        "only partly, and HC₃ and max(HC₂, OLS) come close to the target. Finally, open \"OVB and measurement error\": at the",
        "initial values (ρ = 1.5, γ = −2.5, δ_AX = 0.8) the short regression converges to −0.5 and flips sign, which is",
        "Simpson's paradox (Agresti & Finlay, Ex. 11.1); with a positive γ the bias inflates the slope without reversing it."
      )
    ))
  )
}

cuidados_alem_reg <- function() {
  list_pt <- list(
    "Forma funcional antes de Breusch-Pagan e White" = paste(
      "Wooldridge (seção 8.3, p. 280) adverte que omitir não linearidades faz os testes de Breusch-Pagan (eqs. 8.15–8.16)",
      "e White (eq. 8.20, sempre sobre ŷ e ŷ², nunca sobre y observado) rejeitarem homocedasticidade mesmo quando",
      "Var(Y | X) é constante."
    ),
    "Por que não usar WLS/GLS automaticamente" = paste(
      "Wooldridge (seção 8.4) mostra ganhos de eficiência do WLS quando Var(u | X) = σ²h(X) e E[Y | X] é linear",
      "(recomendando ainda EPs robustos pós-WLS), mas Angrist e Pischke (seção 3.4.1, pp. 67–68) ressaltam que, sob CEF",
      "não linear, reponderar por 1/h(X) altera o estimando populacional e deixa de estimar a melhor aproximação MMSE da CEF."
    ),
    "Maus controles (bad controls)" = paste(
      "Controlar só elimina viés de seleção sob independência condicional para variáveis pré-tratamento (Angrist e",
      "Pischke, seção 3.2.3, pp. 47–51): incluir variáveis determinadas depois de X (desfechos intermediários) introduz",
      "viés de seleção mesmo quando X foi aleatorizado."
    ),
    "Agrupamento (clustering) supera heterocedasticidade" = paste(
      "HC₀–HC₃ supõem observações independentes; se os erros forem correlacionados dentro de turmas, municípios ou",
      "estados (fator de Moulton; Moulton, 1986), é indispensável clusterizar no nível do grupo (Angrist e Pischke, seção 8.2)."
    )
  )
  list_en <- list(
    "Check functional form before Breusch-Pagan and White" = paste(
      "Wooldridge (section 8.3, p. 280) warns that omitting nonlinear terms causes Breusch-Pagan (eqs. 8.15–8.16) and",
      "White's special test (eq. 8.20, always regressing û² on ŷ and ŷ², never on observed y) to reject homoscedasticity",
      "even when Var(Y | X) is constant."
    ),
    "Why not apply WLS/GLS automatically" = paste(
      "Wooldridge (section 8.4) shows efficiency gains from WLS when Var(u | X) = σ²h(X) and E[Y | X] is truly linear",
      "(still advising robust SEs after WLS), whereas Angrist and Pischke (section 3.4.1, pp. 67–68) emphasize that under",
      "a nonlinear CEF, weighting by 1/h(X) changes the population estimand away from the MMSE linear approximation."
    ),
    "Avoid post-treatment bad controls" = paste(
      "Conditioning removes selection bias only for pre-treatment covariates under conditional independence (Angrist &",
      "Pischke, section 3.2.3, pp. 47–51): controlling for variables partially determined by X introduces selection bias",
      "even when X itself was randomized."
    ),
    "Clustering dominates heteroscedasticity" = paste(
      "HC₀–HC₃ assume independent observations; whenever errors correlate within classrooms, municipalities or states",
      "(the Moulton factor; Moulton, 1986), standard errors must be clustered at the group level (Angrist & Pischke, section 8.2)."
    )
  )
  tr(list_pt, list_en)
}
