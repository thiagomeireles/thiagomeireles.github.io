# =============================================================================
# Script:  dados.R (cálculos puros e exemplos dos livros de Análise de variância)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-14
#
# Entrada:
#   - Parâmetros e escolhas fornecidos pelos módulos de interface
# Saída:
#   - Presets verificados (Morettin e Bussab Cap. 15, Agresti e Finlay Cap. 12,
#     Casella e Berger Cap. 11 e Gelman et al. Cap. 5), funções puras de ANOVA,
#     diagnóstico (Bartlett, Welch, Kruskal-Wallis), comparações múltiplas
#     (t sem ajuste, Tukey HSD, Bonferroni, Scheffé e contrastes lineares),
#     modelo normal hierárquico exato em grade e textos bilíngues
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

# Deslocamento horizontal determinístico dentro de cada grupo para pontos não
# saltarem ao alternar entre os modos claro e escuro
jitter_deterministico <- function(grupo, amplitude = 0.13) {
  idx_por_grupo <- ave(seq_along(grupo), grupo, FUN = seq_along)
  tam_grupo <- ave(seq_along(grupo), grupo, FUN = length)
  pos_rel <- ifelse(tam_grupo <= 1, 0, (idx_por_grupo - 1) / (tam_grupo - 1) - 0.5)
  amplitude * sin(seq_along(grupo) * 2.399963) * (0.45 + abs(pos_rel))
}

presets_anova <- function() {
  # Morettin e Bussab, Tabela 15.1 (p. 423): n = 20 indivíduos
  y_mb151 <- c(96, 92, 106, 100, 98, 104, 110, 101, 116, 106, 109, 100, 112, 105, 118, 108, 113, 112, 127, 117)
  sexo_cod <- c("H", "M", "H", "M", "M", "H", "H", "M", "M", "H", "H", "M", "M", "M", "H", "H", "M", "M", "H", "H")
  rot_sexo <- tr(c("Homens", "Mulheres"), c("Men", "Women"))
  fator_sexo <- factor(ifelse(sexo_cod == "H", rot_sexo[1], rot_sexo[2]), levels = rot_sexo)

  rot_idade <- tr(paste0(c(20, 25, 30, 35, 40), " anos"), paste0("Age ", c(20, 25, 30, 35, 40)))
  fator_idade <- factor(rep(rot_idade, each = 4L), levels = rot_idade)

  # Morettin e Bussab, Tabela 15.2 (p. 424): avaliação por período (n = 7, 6, 8)
  rot_per <- tr(c("Manhã", "Tarde", "Noite"), c("Morning", "Afternoon", "Evening"))
  y_mb152 <- c(
    4.2, 4.0, 3.1, 2.7, 2.3, 3.3, 4.1,
    2.7, 2.4, 2.4, 2.2, 1.9, 1.8,
    4.6, 3.9, 3.8, 3.7, 3.6, 3.5, 3.4, 2.8
  )
  fator_per <- factor(rep(rot_per, times = c(7L, 6L, 8L)), levels = rot_per)

  # Morettin e Bussab, Tabela 15.3 (p. 424): perda de peso em 3 regimes (n = 6, 6, 6)
  rot_reg <- tr(paste("Regime", 1:3), paste("Diet", 1:3))
  y_mb153 <- c(
    11.8, 10.5, 12.5, 12.3, 15.5, 11.4,
    7.4, 9.7, 8.2, 7.2, 8.6, 7.1,
    10.5, 11.2, 11.8, 13.1, 14.0, 9.8
  )
  fator_reg <- factor(rep(rot_reg, each = 6L), levels = rot_reg)

  # Agresti e Finlay, Tabela 12.1 (p. 370): ideologia política por partido (GSS 2004, N = 276)
  rot_part <- tr(c("Democrata", "Independente", "Republicano"), c("Democrat", "Independent", "Republican"))
  y_af121 <- c(
    rep(1:7, c(9L, 20L, 17L, 36L, 4L, 5L, 0L)),
    rep(1:7, c(7L, 11L, 17L, 48L, 12L, 11L, 5L)),
    rep(1:7, c(0L, 2L, 7L, 23L, 23L, 17L, 2L))
  )
  fator_part <- factor(rep(rot_part, times = c(91L, 111L, 74L)), levels = rot_part)

  # Casella e Berger, Exs. 11.2.1 e 11.2.12: toxinas em trutas (k = 4, N = 19)
  rot_truta <- tr(c("Toxina 1", "Toxina 2", "Toxina 3", "Controle"), c("Toxin 1", "Toxin 2", "Toxin 3", "Control"))
  y_cb <- c(28, 23, 14, 27, 33, 36, 34, 29, 31, 34, 18, 21, 20, 22, 24, 11, 14, 11, 16)
  fator_truta <- factor(rep(rot_truta, times = c(4L, 6L, 5L, 4L)), levels = rot_truta)

  list(
    mb_15_1_idade = list(
      rotulo = tr(
        "Morettin e Bussab, Ex. 15.1 (idade): tempo de reação (I = 5, n = 20)",
        "Morettin & Bussab, Ex. 15.1 (age): reaction time (I = 5, n = 20)"
      ),
      curto = tr("Ex. 15.1 de Morettin e Bussab (fator idade, I = 5, n = 20)", "Morettin & Bussab Ex. 15.1 (age factor, I = 5, n = 20)"),
      simulado = FALSE,
      alpha = 0.05,
      digitos = 2L,
      eixo_x = tr("Faixa etária", "Age group"),
      eixo_y = tr("Tempo de reação (Y)", "Reaction time (Y)"),
      df = data.frame(grupo = fator_idade, y = y_mb151, stringsAsFactors = FALSE),
      nota = tr(
        paste(
          "Tabela 15.1 (p. 423) e Tabela 15.7 (p. 437): cinco faixas etárias com nᵢ = 4 observações.",
          "SQEntre = 819,00 (gl = 4), SQDentro = 554,00 (gl = 15, Sₑ = 6,08), F = 5,54 (valor-p = 0,0061, Quadro 15.1,",
          "p. 443) e R² = 59,65%. Nas comparações (Exs. 15.5–15.6, pp. 440–441), o par 25 vs. 40 anos (diferença 14,00)",
          "separa Tukey HSD (margem 13,27) de Bonferroni (14,12 exata; 14,78 interpolada no livro) e Scheffé (15,02)."
        ),
        paste(
          "Table 15.1 (p. 423) and Table 15.7 (p. 437): five age groups with nᵢ = 4 observations each.",
          "SSBetween = 819.00 (df = 4), SSWithin = 554.00 (df = 15, Sₑ = 6.08), F = 5.54 (p-value = 0.0061, Box 15.1,",
          "p. 443) and R² = 59.65%. In multiple comparisons (Exs. 15.5–15.6, pp. 440–441), the 25 vs. 40 pair (diff 14.00)",
          "separates Tukey HSD (margin 13.27) from Bonferroni (14.12 exact; 14.78 linearly interpolated in the book) and Scheffé (15.02)."
        )
      )
    ),
    mb_15_1_sexo = list(
      rotulo = tr(
        "Morettin e Bussab, Ex. 15.1 (sexo): equivalência F = t² (I = 2, n = 20)",
        "Morettin & Bussab, Ex. 15.1 (sex): F = t² equivalence (I = 2, n = 20)"
      ),
      curto = tr("Ex. 15.1 de Morettin e Bussab (fator sexo, I = 2, n = 20)", "Morettin & Bussab Ex. 15.1 (sex factor, I = 2, n = 20)"),
      simulado = FALSE,
      alpha = 0.05,
      digitos = 2L,
      eixo_x = tr("Sexo", "Sex"),
      eixo_y = tr("Tempo de reação (Y)", "Reaction time (Y)"),
      df = data.frame(grupo = fator_sexo, y = y_mb151, stringsAsFactors = FALSE),
      nota = tr(
        paste(
          "Seção 15.2 e Tabela 15.6 (pp. 425–434; Ex. 15.4, p. 434): mesmos 20 indivíduos classificados por sexo",
          "(n₁ = n₂ = 10; médias 110,10 e 104,90). SQEntre = 135,20, SQDentro = 1.237,80 (Sₑ = 8,29), R² = 9,85%",
          "e F = 1,966 (impresso 1,97) = t₀² (t₀ = 1,402, impresso 1,40 na p. 432, eq. 15.36), valor-p = 0,1779."
        ),
        paste(
          "Section 15.2 and Table 15.6 (pp. 425–434; Ex. 15.4, p. 434): the same 20 subjects grouped by sex",
          "(n₁ = n₂ = 10; means 110.10 and 104.90). SSBetween = 135.20, SSWithin = 1,237.80 (Sₑ = 8.29), R² = 9.85%",
          "and F = 1.966 (printed 1.97) = t₀² (t₀ = 1.402, printed 1.40 on p. 432, eq. 15.36), p-value = 0.1779."
        )
      )
    ),
    mb_15_2_periodo = list(
      rotulo = tr(
        "Morettin e Bussab, Ex. 15.2: avaliação por período (I = 3, n = 7, 6, 8)",
        "Morettin & Bussab, Ex. 15.2: course rating by shift (I = 3, n = 7, 6, 8)"
      ),
      curto = tr("Ex. 15.2 de Morettin e Bussab (período do curso, n = 21)", "Morettin & Bussab Ex. 15.2 (course shift, n = 21)"),
      simulado = FALSE,
      alpha = 0.05,
      digitos = 2L,
      eixo_x = tr("Período", "Course shift"),
      eixo_y = tr("Nota média (1 a 5)", "Mean rating (1 to 5)"),
      df = data.frame(grupo = fator_per, y = y_mb152, stringsAsFactors = FALSE),
      nota = tr(
        paste(
          "Tabela 15.2 (p. 424) e Probs. 15.1–15.2 e 15.20 (pp. 425, 447 e 535): grupos desbalanceados (n = 7, 6, 8).",
          "Com a restrição ponderada Σ nᵢα̂ᵢ = 0, μ̂ = 3,16 e α̂ = (0,22; −0,93; 0,50). F = 11,97 (gl = 2 e 18,",
          "valor-p = 0,0005), indicando avaliação inferior no período da tarde frente a manhã e noite."
        ),
        paste(
          "Table 15.2 (p. 424) and Probs. 15.1–15.2 and 15.20 (pp. 425, 447 and 535): unbalanced groups (n = 7, 6, 8).",
          "Under the weighted constraint Σ nᵢα̂ᵢ = 0, μ̂ = 3.16 and α̂ = (0.22, −0.93, 0.50). F = 11.97 (df = 2 and 18,",
          "p-value = 0.0005), showing lower ratings in the afternoon shift than in the morning and evening shifts."
        )
      )
    ),
    mb_15_3_regimes = list(
      rotulo = tr(
        "Morettin e Bussab, Ex. 15.3: perda de peso em 3 regimes (I = 3, n = 18)",
        "Morettin & Bussab, Ex. 15.3: weight loss across 3 diets (I = 3, n = 18)"
      ),
      curto = tr("Ex. 15.3 de Morettin e Bussab (três regimes, n = 18)", "Morettin & Bussab Ex. 15.3 (three diets, n = 18)"),
      simulado = FALSE,
      alpha = 0.05,
      digitos = 2L,
      eixo_x = tr("Regime alimentar", "Diet"),
      eixo_y = tr("Perda de peso em 1 mês (kg)", "1-month weight loss (kg)"),
      df = data.frame(grupo = fator_reg, y = y_mb153, stringsAsFactors = FALSE),
      nota = tr(
        paste(
          "Tabela 15.3 (p. 424) e Probs. 15.2 e 15.20–15.22 (pp. 425, 447 e 535): seis homens por regime (n = 18).",
          "μ̂ = 10,70 kg e α̂ = (1,63; −2,67; 1,03); SQEntre = 65,08, SQDentro = 32,22 (Sₑ = 1,47), F = 15,15",
          "(valor-p = 0,0003). O Regime 2 perde menos peso que os Regimes 1 e 3, que não diferem entre si. Para o",
          "Prob. 15.22, a resposta da p. 535 traz M/C = 2,01 (valor-p = 0,367), que não se reproduz pela seção 15.5:",
          "a conta com estes dados dá K² = 1,31 (valor-p = 0,520), com a mesma decisão de variâncias iguais."
        ),
        paste(
          "Table 15.3 (p. 424) and Probs. 15.2 and 15.20–15.22 (pp. 425, 447 and 535): six men per diet (n = 18).",
          "μ̂ = 10.70 kg and α̂ = (1.63, −2.67, 1.03); SSBetween = 65.08, SSWithin = 32.22 (Sₑ = 1.47), F = 15.15",
          "(p-value = 0.0003). Diet 2 yields less weight loss than Diets 1 and 3, which do not differ from each other.",
          "For Prob. 15.22, the answer on p. 535 gives M/C = 2.01 (p-value = 0.367), which section 15.5 does not reproduce:",
          "the computation with these data gives K² = 1.31 (p-value = 0.520), with the same equal-variance decision."
        )
      )
    ),
    af_12_1_ideologia = list(
      rotulo = tr(
        "Agresti e Finlay, Exs. 12.1–12.4: ideologia por partido (GSS, N = 276)",
        "Agresti & Finlay, Exs. 12.1–12.4: ideology by party ID (GSS, N = 276)"
      ),
      curto = tr("Exs. 12.1–12.4 de Agresti e Finlay (ideologia × partido, N = 276)", "Agresti & Finlay Exs. 12.1–12.4 (ideology × party ID, N = 276)"),
      simulado = FALSE,
      alpha = 0.05,
      digitos = 2L,
      eixo_x = tr("Identificação partidária", "Party ID"),
      eixo_y = tr("Ideologia política (1 = liberal, 7 = conservador)", "Political ideology (1 = liberal, 7 = conservative)"),
      df = data.frame(grupo = fator_part, y = y_af121, stringsAsFactors = FALSE),
      nota = tr(
        paste(
          "Tabelas 12.1–12.3 e 12.7 (pp. 370–381): adultos de 18 a 30 anos no GSS 2004 (n = 91, 111 e 74; médias 3,23;",
          "3,90 e 4,70). SQEntre = 88,43 (gl = 2), SQDentro = 459,52 (gl = 273, s = 1,30) e F = 26,27 (impresso 26,3,",
          "valor-p < 0,0001). Na Tabela 12.3 (p. 378), os três pares diferem de zero tanto por Bonferroni quanto por Tukey."
        ),
        paste(
          "Tables 12.1–12.3 and 12.7 (pp. 370–381): GSS 2004 respondents aged 18–30 (n = 91, 111 and 74; means 3.23,",
          "3.90 and 4.70). SSBetween = 88.43 (df = 2), SSWithin = 459.52 (df = 273, s = 1.30) and F = 26.27 (printed 26.3,",
          "p-value < 0.0001). In Table 12.3 (p. 378), all three pairs exclude zero under both Bonferroni and Tukey."
        )
      )
    ),
    cb_11_2_trutas = list(
      rotulo = tr(
        "Casella e Berger, Exs. 11.2.1 e 11.2.12: toxinas em trutas (k = 4, N = 19)",
        "Casella & Berger, Exs. 11.2.1 & 11.2.12: trout liver toxins (k = 4, N = 19)"
      ),
      curto = tr("Exs. 11.2.1 e 11.2.12 de Casella e Berger (trutas, k = 4, N = 19)", "Casella & Berger Exs. 11.2.1 & 11.2.12 (trout toxins, k = 4, N = 19)"),
      simulado = FALSE,
      alpha = 0.05,
      digitos = 2L,
      eixo_x = tr("Tratamento", "Treatment"),
      eixo_y = tr("Deterioração hepática (unidades padronizadas)", "Liver deterioration (standardized units)"),
      df = data.frame(grupo = fator_truta, y = y_cb, stringsAsFactors = FALSE),
      nota = tr(
        paste(
          "Seção 11.2 (Exs. 11.2.1 e 11.2.12): três toxinas (n = 4, 6 e 5) e grupo controle (n = 4).",
          "SQEntre = 995,90 (gl = 3, QM = 331,97), SQDentro = 190,83 (gl = 15, Sₚ² = 12,72) e F = 26,09",
          "(valor-p < 0,0001). Na Aba 3, avalie o contraste composto Controle vs. média das três toxinas."
        ),
        paste(
          "Section 11.2 (Exs. 11.2.1 and 11.2.12): three toxins (n = 4, 6 and 5) and a control group (n = 4).",
          "SSBetween = 995.90 (df = 3, MS = 331.97), SSWithin = 190.83 (df = 15, Sₚ² = 12.72) and F = 26.09",
          "(p-value < 0.0001). On Tab 3, inspect the composite contrast Control vs. average of the three toxins."
        )
      )
    ),
    sim_normal = list(
      rotulo = tr(
        "Simulação: subpopulações normais homocedásticas N(μᵢ, σₑ²)",
        "Simulation: homoscedastic normal subpopulations N(μᵢ, σₑ²)"
      ),
      curto = tr("Simulação normal homocedástica", "Homoscedastic normal simulation"),
      simulado = TRUE,
      alpha = 0.05,
      digitos = 2L,
      eixo_x = tr("Grupo", "Group"),
      eixo_y = "Y",
      df = NULL,
      nota = tr(
        paste(
          "Amostras independentes yᵢⱼ = μᵢ + eᵢⱼ com eᵢⱼ ~ N(0, σₑ²) geradas sobre uma matriz padronizada fixa:",
          "ao mover Δ, σₑ, I ou nᵢ, os mesmos erros padronizados são reescalados para isolar o efeito de cada parâmetro."
        ),
        paste(
          "Independent samples yᵢⱼ = μᵢ + eᵢⱼ with eᵢⱼ ~ N(0, σₑ²) built from a fixed standardized matrix:",
          "moving Δ, σₑ, I or nᵢ rescales the exact same standardized errors to isolate each parameter's effect."
        )
      )
    )
  )
}

# Matriz padronizada N(0, 1) reutilizável para k <= 5 grupos e n <= 40 por grupo
gerar_base_anova <- function(k_max = 5L, n_max = 40L) {
  matrix(stats::rnorm(as.integer(k_max) * as.integer(n_max)), nrow = as.integer(k_max), ncol = as.integer(n_max))
}

montar_df_simulado_anova <- function(base_z, k_grupos = 3L, n_grupo = 15L, sep_medias = 3, sd_dentro = 4) {
  k_grupos <- as.integer(k_grupos)
  n_grupo <- as.integer(n_grupo)
  idx_k <- seq_len(k_grupos)
  medias_reais <- 50 + (idx_k - mean(idx_k)) * sep_medias
  nomes <- paste0("G", idx_k)
  y_vec <- unlist(purrr::map(idx_k, \(i) medias_reais[i] + sd_dentro * base_z[i, seq_len(n_grupo)]))
  data.frame(
    grupo = factor(rep(nomes, each = n_grupo), levels = nomes),
    y = y_vec,
    stringsAsFactors = FALSE
  )
}

calcular_anova_um_fator <- function(
  df,
  alpha = 0.05,
  rotulo_curto = "",
  eixo_x = tr("Grupo", "Group"),
  eixo_y = "Y",
  digitos = 2L
) {
  df$grupo <- droplevels(as.factor(df$grupo))
  niveis <- levels(df$grupo)
  k <- length(niveis)
  n_tot <- nrow(df)

  grupos_y <- split(df$y, df$grupo)
  ns_g <- purrr::map_int(grupos_y, length)
  medias_g <- purrr::map_dbl(grupos_y, mean)
  vars_g <- purrr::map_dbl(grupos_y, stats::var)
  sds_g <- sqrt(vars_g)

  media_geral <- mean(df$y)
  alpha_hat <- limpar_zero(medias_g - media_geral)

  sq_ent <- limpar_zero(sum(ns_g * (medias_g - media_geral)^2))
  sq_den <- limpar_zero(sum((ns_g - 1L) * vars_g))
  sq_tot <- limpar_zero(sum((df$y - media_geral)^2))

  gl_ent <- k - 1L
  gl_den <- n_tot - k
  gl_tot <- n_tot - 1L

  qm_ent <- sq_ent / gl_ent
  qm_den <- sq_den / gl_den
  qm_tot <- sq_tot / gl_tot
  se <- sqrt(qm_den)
  s_tot <- sqrt(qm_tot)

  f_val <- if (qm_den > 0) qm_ent / qm_den else Inf
  f_crit <- stats::qf(1 - alpha, df1 = gl_ent, df2 = gl_den)
  p_val <- stats::pf(f_val, df1 = gl_ent, df2 = gl_den, lower.tail = FALSE)
  rejeita <- is.finite(p_val) && (p_val < alpha)
  r2 <- if (sq_tot > 0) sq_ent / sq_tot else 0

  # Equivalência descritiva do Cap. 4 (Morettin e Bussab, eq. 4.13, p. 88, e Prob. 15.27, p. 448)
  var_dentro_n <- sum(ns_g * purrr::map_dbl(grupos_y, \(v) mean((v - mean(v))^2))) / n_tot
  var_total_n <- mean((df$y - media_geral)^2)

  # Caso I = 2: F = T^2 (Morettin e Bussab, eq. 15.36, p. 434; Agresti e Finlay, seção 12.1, pp. 375–376)
  t_dois <- if (k == 2L && se > 0) {
    unname((medias_g[1] - medias_g[2]) / (se * sqrt(1 / ns_g[1] + 1 / ns_g[2])))
  } else {
    NA_real_
  }

  # ICs para médias mu_i e IPs para nova observação Y_{if} (eq. 15.24 e Prob. 15.25)
  t_crit <- stats::qt(1 - alpha / 2, df = gl_den)
  ep_medias <- se / sqrt(ns_g)
  ep_pred <- se * sqrt(1 + 1 / ns_g)

  resumo_grupos <- data.frame(
    grupo = factor(niveis, levels = niveis),
    n = as.integer(ns_g),
    media = as.numeric(medias_g),
    efeito = as.numeric(alpha_hat),
    dp = as.numeric(sds_g),
    variancia = as.numeric(vars_g),
    ic_inf = as.numeric(medias_g - t_crit * ep_medias),
    ic_sup = as.numeric(medias_g + t_crit * ep_medias),
    ip_inf = as.numeric(medias_g - t_crit * ep_pred),
    ip_sup = as.numeric(medias_g + t_crit * ep_pred),
    stringsAsFactors = FALSE
  )

  # Regressão equivalente com I - 1 dummies e última categoria como referência (Agresti e Finlay, seção 12.3)
  ref_idx <- k
  reg_intercepto <- unname(medias_g[ref_idx])
  reg_betas <- unname(medias_g[-ref_idx] - medias_g[ref_idx])
  reg_nomes <- niveis[-ref_idx]
  reg_ref <- niveis[ref_idx]

  # Teste de Bartlett com M e C explícitos (Morettin e Bussab, seção 15.5, p. 442; Bartlett, 1937)
  bart_valido <- all(ns_g > 1L) && all(vars_g > 0) && qm_den > 0
  if (bart_valido) {
    bart_m <- limpar_zero(gl_den * log(qm_den) - sum((ns_g - 1L) * log(vars_g)))
    bart_c <- 1 + (1 / (3 * (k - 1L))) * (sum(1 / (ns_g - 1L)) - 1 / gl_den)
    bart_k2 <- bart_m / bart_c
    bart_p <- stats::pchisq(bart_k2, df = k - 1L, lower.tail = FALSE)
  } else {
    bart_m <- NA_real_
    bart_c <- NA_real_
    bart_k2 <- NA_real_
    bart_p <- NA_real_
  }

  # ANOVA de Welch sem supor variâncias iguais (Welch, 1951)
  if (bart_valido) {
    w_res <- stats::oneway.test(y ~ grupo, data = df, var.equal = FALSE)
    welch_f <- unname(w_res$statistic)
    welch_gl1 <- unname(w_res$parameter[1])
    welch_gl2 <- unname(w_res$parameter[2])
    welch_p <- w_res$p.value
  } else {
    welch_f <- NA_real_
    welch_gl1 <- NA_real_
    welch_gl2 <- NA_real_
    welch_p <- NA_real_
  }

  # Teste de Kruskal-Wallis por postos (Kruskal e Wallis, 1952; Agresti e Finlay, seção 12.8, pp. 401–402)
  kw_res <- stats::kruskal.test(y ~ grupo, data = df)
  kw_h <- unname(kw_res$statistic)
  kw_p <- kw_res$p.value

  idx_grupo_obs <- as.integer(df$grupo)
  ajustados <- as.numeric(medias_g[idx_grupo_obs])
  residuos <- df$y - ajustados
  razao_dp <- if (min(sds_g) > 0) max(sds_g) / min(sds_g) else Inf

  list(
    df = df,
    niveis = niveis,
    k = k,
    n_tot = n_tot,
    balanceado = (max(ns_g) == min(ns_g)),
    ns_g = as.numeric(ns_g),
    medias_g = as.numeric(medias_g),
    vars_g = as.numeric(vars_g),
    sds_g = as.numeric(sds_g),
    media_geral = media_geral,
    alpha_hat = as.numeric(alpha_hat),
    sq_ent = sq_ent,
    sq_den = sq_den,
    sq_tot = sq_tot,
    gl_ent = gl_ent,
    gl_den = gl_den,
    gl_tot = gl_tot,
    qm_ent = qm_ent,
    qm_den = qm_den,
    qm_tot = qm_tot,
    se = se,
    s_tot = s_tot,
    f_val = f_val,
    f_crit = f_crit,
    p_val = p_val,
    rejeita = rejeita,
    alpha = alpha,
    r2 = r2,
    var_dentro_n = var_dentro_n,
    var_total_n = var_total_n,
    t_dois = t_dois,
    t_crit = t_crit,
    resumo_grupos = resumo_grupos,
    reg_ref = reg_ref,
    reg_nomes = reg_nomes,
    reg_intercepto = reg_intercepto,
    reg_betas = reg_betas,
    bart_m = bart_m,
    bart_c = bart_c,
    bart_k2 = bart_k2,
    bart_p = bart_p,
    welch_f = welch_f,
    welch_gl1 = welch_gl1,
    welch_gl2 = welch_gl2,
    welch_p = welch_p,
    kw_h = kw_h,
    kw_p = kw_p,
    razao_dp = razao_dp,
    ajustados = ajustados,
    residuos = residuos,
    rotulo_curto = rotulo_curto,
    eixo_x = eixo_x,
    eixo_y = eixo_y,
    digitos = digitos
  )
}

# Cenários de diagnóstico da Aba 2 (base padronizada fixa para permitir comparação limpa)
cenarios_pressupostos <- function() {
  list(
    aba1 = list(
      rotulo = tr("Dados ativos da Aba 1 (sincronizado)", "Active dataset from Tab 1 (synced)"),
      simulado = FALSE,
      nota = ""
    ),
    sim_homoced = list(
      rotulo = tr(
        "Diagnóstico: normais homocedásticas (n = 12, 12, 12; σ = 4, 4, 4)",
        "Diagnostic: homoscedastic normals (n = 12, 12, 12; σ = 4, 4, 4)"
      ),
      simulado = TRUE,
      ns = c(12L, 12L, 12L),
      medias = c(48, 51, 55),
      sds = c(4, 4, 4),
      dist = "normal",
      nota = tr(
        "Todas as suposições clássicas valem: os resíduos têm dispersão semelhante nos três grupos e seguem a reta no Q-Q.",
        "All classical assumptions hold: residuals show similar spread across all three groups and track the Q-Q line."
      )
    ),
    sim_hetero_bal = list(
      rotulo = tr(
        "Diagnóstico: variâncias desiguais com nᵢ iguais (n = 15, 15, 15; σ = 2, 4, 8)",
        "Diagnostic: unequal variances with equal nᵢ (n = 15, 15, 15; σ = 2, 4, 8)"
      ),
      simulado = TRUE,
      ns = c(15L, 15L, 15L),
      medias = c(50, 50, 50),
      sds = c(2, 4, 8),
      dist = "normal",
      nota = tr(
        paste(
          "Sob H₀ verdadeira (μ₁ = μ₂ = μ₃ = 50) e tamanhos iguais, Bartlett tende a acusar σ₁ ≠ σ₃ (máx Sᵢ / mín Sᵢ > 2),",
          "mas o teste F clássico mantém o erro Tipo I próximo do nível nominal (Box, 1954; Agresti e Finlay, seção 12.8, p. 401)."
        ),
        paste(
          "Under a true H₀ (μ₁ = μ₂ = μ₃ = 50) with equal group sizes, Bartlett tends to flag σ₁ ≠ σ₃ (max Sᵢ / min Sᵢ > 2),",
          "yet the classical F test keeps its Type I error close to the nominal level (Box, 1954; Agresti & Finlay, section 12.8, p. 401)."
        )
      )
    ),
    sim_hetero_liberal = list(
      rotulo = tr(
        "Diagnóstico: menor grupo mais disperso (n = 6, 15, 30; σ = 9, 3, 2)",
        "Diagnostic: smallest group most dispersed (n = 6, 15, 30; σ = 9, 3, 2)"
      ),
      simulado = TRUE,
      ns = c(6L, 15L, 30L),
      medias = c(50, 50, 50),
      sds = c(9, 3, 2),
      dist = "normal",
      nota = tr(
        paste(
          "Sob H₀ verdadeira, o grupo grande domina Sₑ² com variância baixa, subestimando a incerteza de ȳ₁:",
          "o F clássico torna-se liberal (rejeita H₀ demais), enquanto o F de Welch corrige os graus de liberdade (Box, 1954; Welch, 1951)."
        ),
        paste(
          "Under a true H₀, the large group dominates Sₑ² with low variance, underestimating the uncertainty of ȳ₁:",
          "the classical F becomes liberal (over-rejects H₀), whereas Welch's F adjusts the degrees of freedom (Box, 1954; Welch, 1951)."
        )
      )
    ),
    sim_cauda_pesada = list(
      rotulo = tr(
        "Diagnóstico: caudas pesadas t(3) homocedásticas (mesma variância nos 3 grupos)",
        "Diagnostic: homoscedastic heavy-tailed t(3) (equal variance across 3 groups)"
      ),
      simulado = TRUE,
      ns = c(20L, 20L, 20L),
      medias = c(48, 50, 54),
      sds = c(4, 4, 4),
      dist = "t3",
      nota = tr(
        paste(
          "Os três grupos têm exatamente o mesmo σ, mas erros t(3) geram pontos extremos nas pontas do Q-Q:",
          "o teste de Bartlett costuma acusar heterocedasticidade falsa por sensibilidade à curtose (Box, 1953),",
          "enquanto Kruskal-Wallis opera sobre os postos."
        ),
        paste(
          "All three groups share the exact same σ, yet t(3) errors create tail departures on the Q-Q plot:",
          "Bartlett's test frequently triggers false heteroscedasticity alerts due to kurtosis sensitivity (Box, 1953),",
          "whereas Kruskal-Wallis operates on ranks."
        )
      )
    ),
    sim_lognormal = list(
      rotulo = tr(
        "Diagnóstico: assimetria positiva (DP proporcional à média; teste log(Y))",
        "Diagnostic: right-skewed log-normal (SD proportional to mean; try log(Y))"
      ),
      simulado = TRUE,
      ns = c(18L, 18L, 18L),
      medias = c(2.2, 2.8, 3.4),
      sds = c(0.55, 0.55, 0.55),
      dist = "lognormal",
      nota = tr(
        paste(
          "Na escala original Y = exp(μᵢ + σZ), a dispersão cresce junto com a média do grupo.",
          "Marque \"Aplicar transformação log(Y)\" para estabilizar a variância e simetrizar os resíduos (Casella e Berger, seção 11.2.1)."
        ),
        paste(
          "On the raw scale Y = exp(μᵢ + σZ), spread grows with the group mean.",
          "Check \"Apply log(Y) transformation\" to stabilize variance and symmetrize the residuals (Casella & Berger, section 11.2.1)."
        )
      )
    )
  )
}

gerar_amostra_pressupostos <- function(cenario_id) {
  cen <- cenarios_pressupostos()[[cenario_id]]
  nomes <- paste0("G", seq_along(cen$ns))
  y_lista <- purrr::pmap(
    list(cen$ns, cen$medias, cen$sds),
    \(ni, mi, si) {
      if (identical(cen$dist, "t3")) {
        # t(3) tem variância 3; divide-se por sqrt(3) para manter Var = si^2 exata
        mi + si * (stats::rt(ni, df = 3) / sqrt(3))
      } else if (identical(cen$dist, "lognormal")) {
        exp(stats::rnorm(ni, mean = mi, sd = si))
      } else {
        stats::rnorm(ni, mean = mi, sd = si)
      }
    }
  )
  data.frame(
    grupo = factor(rep(nomes, times = cen$ns), levels = nomes),
    y = unlist(y_lista),
    stringsAsFactors = FALSE
  )
}

# Quantis empíricos p_i = (i - 0,5)/n (Morettin e Bussab, seção 3.3 e Fig. 14.4)
dados_qq_residuos <- function(residuos) {
  n <- length(residuos)
  ord <- sort(residuos)
  probs <- (seq_len(n) - 0.5) / n
  z_teo <- stats::qnorm(probs)
  q_y <- as.numeric(stats::quantile(ord, probs = c(0.25, 0.75), type = 5))
  q_x <- stats::qnorm(c(0.25, 0.75))
  inclinacao <- if (diff(q_x) > 0) diff(q_y) / diff(q_x) else 1
  intercepto <- q_y[1] - inclinacao * q_x[1]
  list(
    df = data.frame(z = z_teo, res = ord, stringsAsFactors = FALSE),
    intercepto = intercepto,
    inclinacao = inclinacao
  )
}

# Comparações par a par pelos 4 métodos (t sem ajuste, Tukey HSD, Bonferroni e Scheffé)
comparacoes_multiplas_anova <- function(an, alpha = 0.05) {
  k <- an$k
  gl <- an$gl_den
  c_pares <- as.integer(k * (k - 1L) / 2L)

  mult_sem <- stats::qt(1 - alpha / 2, df = gl)
  mult_tukey <- if (k > 2L) stats::qtukey(1 - alpha, nmeans = k, df = gl) / sqrt(2) else mult_sem
  mult_bonf <- stats::qt(1 - alpha / (2 * c_pares), df = gl)
  mult_scheffe <- sqrt((k - 1L) * stats::qf(1 - alpha, df1 = k - 1L, df2 = gl))

  idx_pares <- utils::combn(k, 2L, simplify = FALSE)
  linhas <- purrr::map(idx_pares, \(par_ij) {
    i <- par_ij[1]
    j <- par_ij[2]
    dif <- an$medias_g[j] - an$medias_g[i]
    ep <- an$se * sqrt(1 / an$ns_g[j] + 1 / an$ns_g[i])
    t_ij <- if (ep > 0) dif / ep else 0
    p_sem <- 2 * stats::pt(-abs(t_ij), df = gl)
    p_tukey <- if (k > 2L) {
      stats::ptukey(sqrt(2) * abs(t_ij), nmeans = k, df = gl, lower.tail = FALSE)
    } else {
      p_sem
    }
    p_bonf <- min(1, c_pares * p_sem)
    p_scheffe <- stats::pf((t_ij^2) / (k - 1L), df1 = k - 1L, df2 = gl, lower.tail = FALSE)

    data.frame(
      par = paste0(an$niveis[j], " - ", an$niveis[i]),
      g_maior = an$niveis[j],
      g_menor = an$niveis[i],
      diff = dif,
      ep = ep,
      t_stat = t_ij,
      sem_inf = dif - mult_sem * ep,
      sem_sup = dif + mult_sem * ep,
      tukey_inf = dif - mult_tukey * ep,
      tukey_sup = dif + mult_tukey * ep,
      bonf_inf = dif - mult_bonf * ep,
      bonf_sup = dif + mult_bonf * ep,
      scheffe_inf = dif - mult_scheffe * ep,
      scheffe_sup = dif + mult_scheffe * ep,
      p_sem = p_sem,
      p_tukey = p_tukey,
      p_bonf = p_bonf,
      p_scheffe = p_scheffe,
      sig_sem = (p_sem < alpha),
      sig_tukey = (p_tukey < alpha),
      sig_bonf = (p_bonf < alpha),
      sig_scheffe = (p_scheffe < alpha),
      stringsAsFactors = FALSE
    )
  })
  tab <- purrr::list_rbind(linhas)

  # FWER sob H0 de c testes t sem ajuste: exata pela amplitude studentizada quando balanceado
  fwer_exata_bal <- if (k > 2L) {
    stats::ptukey(sqrt(2) * mult_sem, nmeans = k, df = gl, lower.tail = FALSE)
  } else {
    alpha
  }
  fwer_indep <- 1 - (1 - alpha)^c_pares
  fwer_boole <- min(1, c_pares * alpha)

  list(
    tabela = tab,
    c_pares = c_pares,
    alpha = alpha,
    mult_sem = mult_sem,
    mult_tukey = mult_tukey,
    mult_bonf = mult_bonf,
    mult_scheffe = mult_scheffe,
    fwer_exata_bal = fwer_exata_bal,
    fwer_indep = fwer_indep,
    fwer_boole = fwer_boole
  )
}

# Contraste linear L = Sigma a_i * mu_i com Sigma a_i = 0 (Casella e Berger, seções 11.2.2–11.2.5)
construir_pesos_contraste <- function(an, tipo = c("ultimo_vs_demais", "maior_menor", "otimo_scheffe")) {
  tipo <- match.arg(tipo)
  k <- an$k
  if (identical(tipo, "ultimo_vs_demais")) {
    a <- c(rep(-1 / (k - 1L), k - 1L), 1)
    rot <- sprintf(
      tr("%s vs. média dos demais (%d grupos)", "%s vs. average of the other %d groups"),
      an$niveis[k], k - 1L
    )
  } else if (identical(tipo, "maior_menor")) {
    i_max <- which.max(an$medias_g)
    i_min <- which.min(an$medias_g)
    if (identical(i_max, i_min)) {
      i_max <- k
      i_min <- 1L
    }
    a <- rep(0, k)
    a[i_max] <- 1
    a[i_min] <- -1
    rot <- sprintf(
      tr("Maior vs. menor média observada (%s − %s)", "Largest vs. smallest observed mean (%s − %s)"),
      an$niveis[i_max], an$niveis[i_min]
    )
  } else {
    # Contraste ótimo do Lema 11.2.7 / Teo. 11.2.8: a_i proporcional a n_i * (ybar_i - ybar)
    bruto <- an$ns_g * (an$medias_g - an$media_geral)
    soma_pos <- sum(bruto[bruto > 0])
    a <- if (soma_pos > 1e-12) bruto / soma_pos else c(-1, 1, rep(0, max(0L, k - 2L)))
    rot <- tr(
      "Contraste maximal de Cauchy-Schwarz: aᵢ ∝ nᵢ(ȳᵢ − ȳ) (Teo. 11.2.8)",
      "Maximal Cauchy-Schwarz contrast: aᵢ ∝ nᵢ(ȳᵢ − ȳ) (Thm. 11.2.8)"
    )
  }
  list(pesos = a, rotulo = rot)
}

avaliar_contraste_linear <- function(an, pesos, rotulo = "", alpha = 0.05) {
  gl <- an$gl_den
  k <- an$k
  est <- sum(pesos * an$medias_g)
  fator_var <- sum((pesos^2) / an$ns_g)
  ep <- an$se * sqrt(fator_var)
  t_stat <- if (ep > 0) est / ep else 0
  sq_c <- if (fator_var > 0) (est^2) / fator_var else 0

  mult_t <- stats::qt(1 - alpha / 2, df = gl)
  mult_s <- sqrt((k - 1L) * stats::qf(1 - alpha, df1 = k - 1L, df2 = gl))

  list(
    rotulo = rotulo,
    pesos = pesos,
    est = est,
    ep = ep,
    t_stat = t_stat,
    f_equiv = (t_stat^2) / (k - 1L),
    sq_contraste = sq_c,
    ic_t = est + c(-1, 1) * mult_t * ep,
    ic_scheffe = est + c(-1, 1) * mult_s * ep,
    p_t = 2 * stats::pt(-abs(t_stat), df = gl),
    p_scheffe = stats::pf((t_stat^2) / (k - 1L), df1 = k - 1L, df2 = gl, lower.tail = FALSE)
  )
}

# Presets e cálculo analítico em grade do modelo normal hierárquico (Gelman et al., Cap. 5, pp. 113–132)
presets_hierarquico <- function() {
  escolas_y <- c(28, 8, -3, 7, -1, 1, 18, 12)
  escolas_s <- c(15, 10, 16, 11, 9, 11, 10, 18)

  list(
    gelman_8_escolas = list(
      rotulo = tr(
        "Gelman et al., Seção 5.5 (Tabela 5.2): oito escolas (SAT-V, J = 8)",
        "Gelman et al., Section 5.5 (Table 5.2): eight schools (SAT-V, J = 8)"
      ),
      simulado = FALSE,
      nomes = paste(tr("Escola", "School"), LETTERS[1:8]),
      nomes_curtos = LETTERS[1:8],
      y = escolas_y,
      sigma = escolas_s,
      n = rep(NA_integer_, 8L),
      tau_max = 45,
      escala_hc = 25,
      corte_destaque = 28,
      nota = tr(
        paste(
          "Tabela 5.2 (p. 120; Rubin, 1981): efeitos estimados yⱼ e erros-padrão σⱼ em 8 experimentos aleatorizados.",
          "Com os inteiros da Tabela 5.2, o pooling completo dá 7,69 (ep = 4,07) e χ² = 4,71 < 7 (nos dados sem",
          "arredondamento citados no texto da p. 120, y₁ = 28,4, σ₁ = 14,9 e χ² = 4,6), deixando τ̂²_ANOVA < 0 (Eq. 5.22,",
          "p. 118). Integrar p(τ | y) encolhe a mediana da Escola A para 10,2 (intervalo a posteriori de 95% [−2,1; 31,6]",
          "na grade do app; a Tabela 5.3, p. 123, resume 200 simulações e traz 10 e [−2; 31])."
        ),
        paste(
          "Table 5.2 (p. 120; Rubin, 1981): estimated coaching effects yⱼ and standard errors σⱼ across 8 randomized trials.",
          "From Table 5.2's rounded integers, complete pooling gives 7.69 (SE = 4.07) and χ² = 4.71 < 7 (in Rubin's unrounded",
          "figures quoted on p. 120, y₁ = 28.4, σ₁ = 14.9 and χ² = 4.6), making τ̂²_ANOVA < 0 (Eq. 5.22, p. 118).",
          "Integrating p(τ | y) shrinks School A's median to 10.2 (95% posterior interval [−2.1, 31.6] on the app's grid;",
          "Table 5.3, p. 123, summarizes 200 simulations and shows 10 and [−2, 31])."
        )
      )
    ),
    gelman_3_escolas = list(
      rotulo = tr(
        "Gelman et al., Seção 5.7 (Fig. 5.10): três primeiras escolas (J = 3)",
        "Gelman et al., Section 5.7 (Fig. 5.10): first three schools (J = 3)"
      ),
      simulado = FALSE,
      nomes = paste(tr("Escola", "School"), LETTERS[1:3]),
      nomes_curtos = LETTERS[1:3],
      y = escolas_y[1:3],
      sigma = escolas_s[1:3],
      n = rep(NA_integer_, 3L),
      tau_max = 120,
      escala_hc = 25,
      corte_destaque = 28,
      nota = tr(
        paste(
          "Seção 5.7 (pp. 131–132, Fig. 5.10; Gelman, 2006): com apenas J = 3 escolas (mínimo para p(τ) ∝ 1 gerar posteriori",
          "própria), a priori uniforme deixa uma cauda direita muito pesada em p(τ | y) e subagrupa as médias: o quantil de",
          "97,5% de τ passa de 500, muito além da janela do gráfico. Alterne para Half-Cauchy(25) na visualização de p(τ | y)",
          "para ver a contenção da cauda superior."
        ),
        paste(
          "Section 5.7 (pp. 131–132, Fig. 5.10; Gelman, 2006): with only J = 3 schools (the minimum for p(τ) ∝ 1 to yield",
          "a proper posterior), the uniform prior leaves an unrealistically heavy right tail in p(τ | y) and underpools:",
          "the 97.5% quantile of τ exceeds 500, far beyond the plot window. Switch to Half-Cauchy(25) in the p(τ | y) view",
          "to see how the upper tail is regularized."
        )
      )
    ),
    sim_5_grupos = list(
      rotulo = tr(
        "Simulação: 5 grupos de tamanhos desiguais (n = 4, 6, 12, 25, 40)",
        "Simulation: 5 groups of unequal sizes (n = 4, 6, 12, 25, 40)"
      ),
      simulado = TRUE,
      nomes = paste0("G", 1:5, " (n=", c(4, 6, 12, 25, 40), ")"),
      nomes_curtos = paste0("G", 1:5),
      y = NULL,
      sigma = NULL,
      n = c(4L, 6L, 12L, 25L, 40L),
      tau_max = 40,
      escala_hc = 15,
      corte_destaque = NA_real_,
      nota = tr(
        paste(
          "Cinco grupos com n = (4, 6, 12, 25, 40) e erros-padrão σⱼ = σ_y / √nⱼ.",
          "Como Bⱼ = σⱼ² / (σⱼ² + τ²) é maior onde nⱼ é menor, G1 (n = 4) encolhe muito mais para μ̂ do que G5 (n = 40)."
        ),
        paste(
          "Five groups with n = (4, 6, 12, 25, 40) and standard errors σⱼ = σ_y / √nⱼ.",
          "Because Bⱼ = σⱼ² / (σⱼ² + τ²) is larger where nⱼ is smaller, G1 (n = 4) shrinks much more toward μ̂ than G5 (n = 40)."
        )
      )
    )
  )
}

gerar_base_hierarquica <- function(ns = c(4L, 6L, 12L, 25L, 40L)) {
  list(
    z_theta = stats::rnorm(length(ns)),
    z_erro = stats::rnorm(length(ns)),
    ns = as.integer(ns)
  )
}

montar_dados_sim_hier <- function(base_h, mu_verdadeiro = 50, tau_real = 5, sigma_y = 8) {
  ns <- base_h$ns
  theta_real <- mu_verdadeiro + tau_real * base_h$z_theta
  sigma_j <- sigma_y / sqrt(ns)
  y_bars <- theta_real + sigma_j * base_h$z_erro
  list(
    y = y_bars,
    sigma = sigma_j,
    n = ns,
    theta_real = theta_real
  )
}

# Avaliação exata do modelo normal hierárquico (Gelman et al., Seção 5.4, Eqs. 5.17, 5.20 e 5.21, pp. 116–118)
calcular_hierarquico_normal <- function(
  y,
  sigma,
  nomes,
  nomes_curtos = nomes,
  n_grupos = rep(NA_integer_, length(y)),
  modo_tau = c("bayes", "fixo"),
  priori = c("uniforme", "half_cauchy"),
  escala_hc = 25,
  tau_fixo = 5,
  tau_max = 45,
  corte_destaque = NA_real_
) {
  modo_tau <- match.arg(modo_tau)
  priori <- match.arg(priori)
  j_tot <- length(y)

  # 1. Agrupamento completo (tau = 0, Eq. 5.13 e p. 120)
  pesos_0 <- 1 / (sigma^2)
  v_pool <- 1 / sum(pesos_0)
  mu_pool <- sum(pesos_0 * y) * v_pool
  se_pool <- sqrt(v_pool)
  chi2_homog <- sum(((y - mu_pool)^2) * pesos_0)
  gl_homog <- j_tot - 1L
  p_homog <- stats::pchisq(chi2_homog, df = gl_homog, lower.tail = FALSE)

  # Estimativa de momentos tipo ANOVA / DerSimonian-Laird (reduz-se a (MSB - MSW)/n da Eq. 5.22 quando sigma_j iguais)
  denom_dl <- sum(pesos_0) - sum(pesos_0^2) / sum(pesos_0)
  tau2_anova_bruto <- if (denom_dl > 0) (chi2_homog - gl_homog) / denom_dl else 0

  # 2. Grade em tau: trecho linear fino até a janela exibida e cauda em escala log até
  # tau_lim. Com priori uniforme, p(tau | y) cai como tau^-(J - 1); com J = 3 a massa
  # além da janela (ex.: tau > 120) passa de 10%, e cortar a grade nela truncaria a cauda
  # que a Seção 5.7 quer mostrar. Massa além de tau_lim = 1e5 com J = 3: cerca de 0,01%.
  tau_vis <- max(tau_max, tau_fixo * 1.25)
  tau_lim <- 1e5
  tau_lin <- seq(0, tau_vis, length.out = 600L)
  tau_cauda <- exp(seq(log(tau_vis), log(tau_lim), length.out = 1201L))[-1]
  tau_g <- c(tau_lin, tau_cauda)
  n_grade <- length(tau_g)
  # Pesos de integração (regra do trapézio em grade não uniforme)
  dif_g <- diff(tau_g)
  dtau <- (c(dif_g, 0) + c(0, dif_g)) / 2
  idx_vis <- seq_along(tau_lin)

  s2_t2 <- outer(tau_g^2, sigma^2, "+")
  w_mat <- 1 / s2_t2
  v_mu_g <- 1 / rowSums(w_mat)
  mu_hat_g <- as.numeric(w_mat %*% y) * v_mu_g

  dif2_mat <- sweep(matrix(y, nrow = n_grade, ncol = j_tot, byrow = TRUE), 1L, mu_hat_g, "-")^2
  log_lik_g <- 0.5 * log(v_mu_g) - 0.5 * rowSums(log(s2_t2)) - 0.5 * rowSums(dif2_mat * w_mat)

  if (identical(priori, "half_cauchy")) {
    log_pri_g <- -log(1 + (tau_g / escala_hc)^2)
    dens_pri_g <- (2 / (pi * escala_hc)) / (1 + (tau_g / escala_hc)^2)
  } else {
    # Priori imprópria: só a forma (constante) importa; o gráfico a desenha em escala própria
    log_pri_g <- rep(0, n_grade)
    dens_pri_g <- rep(NA_real_, n_grade)
  }

  log_post_g <- log_lik_g + log_pri_g
  nucleo <- exp(log_post_g - max(log_post_g))
  p_tau <- nucleo * dtau
  dens_post_g <- nucleo / sum(p_tau)
  p_tau <- p_tau / sum(p_tau)

  # B_j(tau) = sigma_j^2 / (sigma_j^2 + tau^2): peso dado a mu_hat(tau)
  b_mat <- sweep(w_mat, 2L, sigma^2, "*")
  e_theta_g <- b_mat * mu_hat_g + sweep(1 - b_mat, 2L, y, "*")
  # Var(theta_j | tau, y) = (1 - B_j)*sigma_j^2 + B_j^2 * V_mu (lei da variância total; Gelman et al. remetem ao Exercício 5.12 na p. 121)
  v_theta_g <- sweep(1 - b_mat, 2L, sigma^2, "*") + (b_mat^2) * v_mu_g

  # Função de distribuição nos nós da grade (trapézio acumulado) e quantis por interpolação linear
  area_seg <- (nucleo[-1] + nucleo[-n_grade]) / 2 * dif_g
  cdf_tau <- c(0, cumsum(area_seg)) / sum(area_seg)
  quantil_tau <- function(prob) stats::approx(cdf_tau, tau_g, xout = prob, ties = "ordered")$y
  tau_moda <- tau_g[which.max(nucleo)]
  tau_mediana <- quantil_tau(0.50)
  tau_q025 <- quantil_tau(0.025)
  tau_q975 <- quantil_tau(0.975)
  tau_media <- sum(p_tau * tau_g)

  # 3. Resumos por grupo conforme modo_tau ("bayes" ou "fixo")
  if (identical(modo_tau, "fixo")) {
    tau_ef <- max(1e-4, tau_fixo)
    w_f <- 1 / (sigma^2 + tau_ef^2)
    v_mu_f <- 1 / sum(w_f)
    mu_hat_f <- sum(w_f * y) * v_mu_f
    b_j <- (sigma^2) / (sigma^2 + tau_ef^2)
    est_parcial <- b_j * mu_hat_f + (1 - b_j) * y
    dp_parcial <- sqrt((1 - b_j) * (sigma^2) + (b_j^2) * v_mu_f)
    q025 <- est_parcial - stats::qnorm(0.975) * dp_parcial
    q50 <- est_parcial
    q975 <- est_parcial + stats::qnorm(0.975) * dp_parcial
    prob_acima <- if (is.finite(corte_destaque)) {
      1 - stats::pnorm(corte_destaque, mean = est_parcial, sd = dp_parcial)
    } else {
      rep(NA_real_, j_tot)
    }
    mu_ref <- mu_hat_f
  } else {
    est_parcial <- as.numeric(crossprod(p_tau, e_theta_g))
    var_marg <- as.numeric(crossprod(p_tau, v_theta_g + e_theta_g^2)) - est_parcial^2
    dp_parcial <- sqrt(pmax(0, var_marg))
    b_j <- as.numeric(crossprod(p_tau, b_mat))
    mu_ref <- sum(p_tau * mu_hat_g)

    sd_theta_g <- sqrt(v_theta_g)
    quantil_mistura <- function(j, prob) {
      lim_inf <- min(e_theta_g[, j] - 4.5 * sd_theta_g[, j]) - 5
      lim_sup <- max(e_theta_g[, j] + 4.5 * sd_theta_g[, j]) + 5
      stats::uniroot(
        \(x) sum(p_tau * stats::pnorm(x, mean = e_theta_g[, j], sd = sd_theta_g[, j])) - prob,
        interval = c(lim_inf, lim_sup),
        tol = 1e-4
      )$root
    }
    idx_j <- seq_len(j_tot)
    q025 <- purrr::map_dbl(idx_j, \(j) quantil_mistura(j, 0.025))
    q50 <- purrr::map_dbl(idx_j, \(j) quantil_mistura(j, 0.50))
    q975 <- purrr::map_dbl(idx_j, \(j) quantil_mistura(j, 0.975))
    prob_acima <- if (is.finite(corte_destaque)) {
      as.numeric(crossprod(p_tau, 1 - stats::pnorm(corte_destaque, mean = e_theta_g, sd = sd_theta_g)))
    } else {
      rep(NA_real_, j_tot)
    }
  }

  tabela <- data.frame(
    grupo = factor(nomes, levels = nomes),
    curto = factor(nomes_curtos, levels = nomes_curtos),
    n = n_grupos,
    sem_pooling = y,
    sigma = sigma,
    sem_inf = y - stats::qnorm(0.975) * sigma,
    sem_sup = y + stats::qnorm(0.975) * sigma,
    peso_b = b_j,
    media_parcial = est_parcial,
    mediana_parcial = q50,
    dp_parcial = dp_parcial,
    parcial_inf = q025,
    parcial_sup = q975,
    prob_acima = prob_acima,
    stringsAsFactors = FALSE
  )

  # Subconjunto da grade para plotagem enxuta das trajetórias E(theta_j | tau, y)
  idx_curva <- unique(round(seq(1L, length(idx_vis), length.out = 160L)))
  curvas_lista <- purrr::map(seq_len(j_tot), \(j) {
    data.frame(
      tau = tau_g[idx_curva],
      grupo = factor(rep(nomes_curtos[j], length(idx_curva)), levels = nomes_curtos),
      esperanca = e_theta_g[idx_curva, j],
      dp_cond = sqrt(v_theta_g[idx_curva, j]),
      stringsAsFactors = FALSE
    )
  })

  list(
    tabela = tabela,
    j_tot = j_tot,
    modo_tau = modo_tau,
    priori = priori,
    escala_hc = escala_hc,
    tau_fixo = tau_fixo,
    mu_pool = mu_pool,
    se_pool = se_pool,
    mu_ref = mu_ref,
    chi2_homog = chi2_homog,
    gl_homog = gl_homog,
    p_homog = p_homog,
    tau2_anova_bruto = tau2_anova_bruto,
    tau_moda = tau_moda,
    tau_mediana = tau_mediana,
    tau_media = tau_media,
    tau_ic = c(tau_q025, tau_q975),
    tau_vis = tau_vis,
    grade_tau = data.frame(
      tau = tau_g[idx_vis],
      dens_post = dens_post_g[idx_vis],
      dens_pri = dens_pri_g[idx_vis],
      stringsAsFactors = FALSE
    ),
    curvas_tau = purrr::list_rbind(curvas_lista),
    corte_destaque = corte_destaque
  )
}

nota_dados_ativos <- function(an) {
  shiny::div(
    class = "alert alert-light border py-2 px-3 mb-2 small",
    shiny::strong(tr("Base ativa da Aba 1: ", "Active Tab 1 dataset: ")),
    sprintf(
      "%s (I = %d, N = %d, F = %s).",
      an$rotulo_curto, an$k, an$n_tot, fmt_num(an$f_val, 2)
    )
  )
}

texto_decomposicao_anova <- function() {
  shiny::tagList(
    shiny::p(tr(
      paste(
        "Em vez de comparar dois grupos por vez, a análise de variância de um fator avalia simultaneamente",
        "H₀: μ₁ = … = μ_I contra a alternativa de que ao menos um par de médias populacionais difere.",
        "Morettin e Bussab (2010, seção 15.2.4, eqs. 15.29–15.30, p. 432) definem SQEntre = SQTotal − SQDentro",
        "como a redução da soma de quadrados dos resíduos ao passar do modelo yᵢⱼ = μ + eᵢⱼ para yᵢⱼ = μᵢ + eᵢⱼ;",
        "Casella e Berger (2002, seção 11.2.6, Teo. 11.2.11) chegam ao mesmo resultado pela identidade algébrica",
        "yᵢⱼ − ȳ = (ȳᵢ − ȳ) + (yᵢⱼ − ȳᵢ), cujo produto cruzado se anula ao somar os quadrados:",
        "SQTotal = SQEntre + SQDentro. De forma mais específica, Agresti e Finlay",
        "(2009, seção 12.1, pp. 371–375) mostram que os dois quadrados médios estimam a mesma variância comum σₑ²",
        "por caminhos independentes (Teorema de Cochran, 1934; Casella e Berger, Miscellanea 11.5.1): QMDentro =",
        "Sₑ² = SQDentro/(N − I) é não viesado com H₀ verdadeira ou falsa, ao passo que QMEntre = SQEntre/(I − 1)",
        "só estima σₑ² sob H₀ e infla quando as médias populacionais se afastam, concentrando o valor-p na cauda",
        "direita de F(I − 1, N − I)."
      ),
      paste(
        "Rather than comparing two groups at a time, one-way analysis of variance simultaneously tests",
        "H₀: μ₁ = … = μ_I against the alternative that at least two population means differ.",
        "Morettin and Bussab (2010, section 15.2.4, eqs. 15.29–15.30, p. 432) define SSBetween = SSTotal − SSWithin",
        "as the reduction in residual sum of squares when moving from the model yᵢⱼ = μ + eᵢⱼ to yᵢⱼ = μᵢ + eᵢⱼ;",
        "Casella and Berger (2002, section 11.2.6, Thm. 11.2.11) reach the same result through the algebraic identity",
        "yᵢⱼ − ȳ = (ȳᵢ − ȳ) + (yᵢⱼ − ȳᵢ), whose cross-product vanishes upon squaring and summing:",
        "SSTotal = SSBetween + SSWithin. More specifically, Agresti and Finlay",
        "(2009, section 12.1, pp. 371–375) show that the two mean squares estimate the same common variance σₑ²",
        "through independent routes (Cochran's Theorem, 1934; Casella and Berger, Miscellanea 11.5.1): MSWithin =",
        "Sₑ² = SSWithin/(N − I) is unbiased whether H₀ holds or not, whereas MSBetween = SSBetween/(I − 1)",
        "estimates σₑ² only under H₀ and inflates as population means separate, placing the p-value strictly in the",
        "right tail of F(I − 1, N − I)."
      )
    )),
    shiny::p(tr(
      paste(
        "A proporção da variação explicada, R² = SQEntre/SQTotal (Morettin e Bussab, eq. 15.33, p. 434), coincide",
        "exatamente com a medida descritiva R² = 1 − var̄/var da seção 4.6 (eq. 4.13, p. 88; Problema 15.27, p. 448).",
        "Quando há apenas I = 2 grupos, a eq. 15.36 (p. 434) e Agresti e Finlay (seção 12.1, pp. 375–376) reduzem",
        "o teste F ao quadrado exato da estatística t combinada (F = T²). Pelo ângulo da regressão, Agresti e Finlay (seção 12.3,",
        "pp. 378–381) formulam a mesma ANOVA como modelo linear sobre I − 1 variáveis indicadoras (dummies),",
        "no qual testar a igualdade das médias equivale a testar H₀: β₁ = … = β_{I−1} = 0."
      ),
      paste(
        "The share of explained variation, R² = SSBetween/SSTotal (Morettin and Bussab, eq. 15.33, p. 434), matches",
        "the descriptive measure R² = 1 − var̄/var from section 4.6 (eq. 4.13, p. 88; Problem 15.27, p. 448).",
        "With only I = 2 groups, eq. 15.36 (p. 434) and Agresti and Finlay (section 12.1, pp. 375–376) reduce",
        "the F statistic to the exact square of the pooled two-sample t statistic (F = T²). From a regression perspective, Agresti and Finlay",
        "(section 12.3, pp. 378–381) cast the same ANOVA as a linear model on I − 1 dummy variables,",
        "where testing equal group means is equivalent to testing H₀: β₁ = … = β_{I−1} = 0."
      )
    )),
    shiny::p(
      class = "mb-0",
      shiny::strong(tr("Experimente: ", "Try this: ")),
      tr(
        paste(
          "selecione o Ex. 15.1 (fator idade) e alterne a visualização para \"ICs das médias μᵢ vs. predição\"",
          "para conferir que em 40 anos o intervalo de confiança da média [110,77; 123,73] é muito mais estreito que o",
          "intervalo de predição individual [102,77; 131,73] (Problema 15.25, pp. 448 e 535), uma vez que a nova observação",
          "incorpora o fator √(1 + 1/nᵢ). Em seguida, passe para o Ex. 15.1 (fator sexo) para verificar F = 1,966 = 1,402² (impressos 1,97 e 1,40)."
        ),
        paste(
          "select Ex. 15.1 (age factor) and switch the plot to \"Mean CIs μᵢ vs. prediction\"",
          "to verify that at age 40 the confidence interval for the mean [110.77, 123.73] is much narrower than the",
          "individual prediction interval [102.77, 131.73] (Problem 15.25, pp. 448 and 535), since a new observation",
          "adds the √(1 + 1/nᵢ) term. Then switch to Ex. 15.1 (sex factor) to verify F = 1.966 = 1.402² (printed 1.97 and 1.40)."
        )
      )
    )
  )
}

cuidados_decomposicao_anova <- function() {
  out <- list(
    a = tr(
      paste(
        "Rejeitar H₀ informa apenas que existe ao menos uma diferença entre as I médias, sem identificar quais pares",
        "diferem nem a magnitude substantiva do contraste (Morettin e Bussab, seção 15.4, p. 439; Casella e Berger,",
        "seção 11.2.2)."
      ),
      paste(
        "Rejecting H₀ tells us only that at least one difference exists among the I means, without identifying which pairs",
        "differ or the substantive magnitude of the contrast (Morettin and Bussab, section 15.4, p. 439; Casella and Berger,",
        "section 11.2.2)."
      )
    ),
    b = tr(
      paste(
        "Escrever yᵢⱼ = μ + αᵢ + eᵢⱼ utiliza I + 1 parâmetros para I médias e gera falta de identificabilidade",
        "(Casella e Berger, Def. 11.2.2); optou-se por exibir tanto as médias de célula ȳᵢ quanto os desvios α̂ᵢ = ȳᵢ − ȳ",
        "sob a restrição ponderada Σ nᵢαᵢ = 0 (Morettin e Bussab, Problema 15.1, p. 425), distinta da soma simples Σ τᵢ = 0",
        "quando os grupos são desbalanceados."
      ),
      paste(
        "Writing yᵢⱼ = μ + αᵢ + eᵢⱼ uses I + 1 parameters for I means and lacks identifiability",
        "(Casella and Berger, Def. 11.2.2); both cell means ȳᵢ and deviations α̂ᵢ = ȳᵢ − ȳ are reported here",
        "under the weighted constraint Σ nᵢαᵢ = 0 (Morettin and Bussab, Problem 15.1, p. 425), which differs from the unweighted Σ τᵢ = 0",
        "whenever group sizes are unbalanced."
      )
    ),
    c = tr(
      paste(
        "Jamais codifique um fator nominal como uma única variável numérica 1, 2, …, I numa regressão: isso imporia",
        "ordem e espaçamento constante entre categorias, ao passo que I − 1 variáveis dummies deixam as I médias livres",
        "(Agresti e Finlay, seção 12.3, pp. 379–380)."
      ),
      paste(
        "Never encode a nominal factor as a single numerical variable 1, 2, …, I in a regression: doing so imposes",
        "an artificial ordering and equal spacing across categories, whereas I − 1 dummy variables leave all I means unconstrained",
        "(Agresti and Finlay, section 12.3, pp. 379–380)."
      )
    ),
    d = tr(
      paste(
        "Diferenças significativas entre grupos observacionais (como identificação partidária no GSS) indicam associação",
        "entre o fator e a média da resposta, ainda que não permitam estabelecer efeito causal sem alocação aleatória",
        "aos tratamentos (Agresti e Finlay, seções 2.2 e 10.1)."
      ),
      paste(
        "Significant differences across observational groups (such as party ID in the GSS) indicate an association",
        "between the factor and the mean response, although a causal effect cannot be established without random assignment",
        "to treatments (Agresti and Finlay, sections 2.2 and 10.1)."
      )
    )
  )
  names(out) <- c(
    tr("Teste global não localiza pares", "Global F does not locate pairs"),
    tr("Identificabilidade e restrição em αᵢ", "Identifiability and constraint on αᵢ"),
    tr("Códigos numéricos vs. dummies", "Numeric codes vs. dummy variables"),
    tr("Associação não é causalidade", "Association is not causation")
  )
  out
}

texto_pressupostos_anova <- function() {
  shiny::tagList(
    shiny::p(tr(
      paste(
        "A distribuição exata F(I − 1, N − I) apoia-se em três suposições sobre os erros eᵢⱼ = yᵢⱼ − μᵢ: amostras",
        "aleatórias independentes dentro dos grupos e entre eles, normalidade em cada subpopulação e variância comum",
        "σ₁² = … = σ_I² = σₑ² (Morettin e Bussab, seção 15.2.1, pp. 425–426; Casella e Berger, seção 11.2.1).",
        "Para aferir a homocedasticidade além da inspeção dos resíduos por nível (Figura 15.3, p. 438), Morettin e",
        "Bussab (seção 15.5, p. 442) apresentam a estatística de Bartlett (1937), K² = M/C, que compara o logaritmo",
        "da variância combinada Sₑ² à média ponderada dos logaritmos das variâncias de cada grupo Sᵢ² sob aproximação",
        "qui-quadrado com I − 1 graus de liberdade."
      ),
      paste(
        "The exact F(I − 1, N − I) distribution relies on three assumptions on the errors eᵢⱼ = yᵢⱼ − μᵢ: independent",
        "random samples within and across groups, normality within each subpopulation and a common variance",
        "σ₁² = … = σ_I² = σₑ² (Morettin and Bussab, section 15.2.1, pp. 425–426; Casella and Berger, section 11.2.1).",
        "To check homoscedasticity beyond plotting residuals by group (Figure 15.3, p. 438), Morettin and",
        "Bussab (section 15.5, p. 442) present Bartlett's (1937) statistic, K² = M/C, which compares the log",
        "of the pooled variance Sₑ² against the weighted sum of log group variances Sᵢ² under a chi-squared",
        "approximation with I − 1 degrees of freedom."
      )
    )),
    shiny::p(tr(
      paste(
        "No entanto, nem toda violação tem o mesmo peso prático. Box (1954) e Agresti e Finlay (seção 12.8, pp. 400–402)",
        "mostram que o teste F tolera desvios moderados de normalidade e, quando os tamanhos amostrais nᵢ são iguais,",
        "também é pouco sensível à desigualdade de variâncias. Por outro lado, se a variância maior recai justamente sobre",
        "o menor grupo, Sₑ² fica dominado pelos grupos grandes mais homogêneos e o F clássico infla a probabilidade de",
        "falso positivo — distorção corrigida pela estatística F ponderada de Welch (1951). Sob assimetria acentuada ou",
        "amostras pequenas com pontos extremos, o teste de Kruskal e Wallis (1952) substitui os valores brutos pelos",
        "postos, e transformações como log(Y) estabilizam variâncias que crescem com a média (Casella e Berger, seção 11.2.1)."
      ),
      paste(
        "Not every violation carries the same practical weight, however. Box (1954) and Agresti and Finlay (section 12.8, pp. 400–402)",
        "show that the F test tolerates moderate departures from normality and, whenever sample sizes nᵢ are equal,",
        "is also insensitive to moderate variance inequality. On the other hand, if the largest variance sits in",
        "the smallest group, Sₑ² is dominated by the larger, tighter groups and the classical F inflates the false-positive",
        "probability — a distortion corrected by Welch's (1951) weighted F statistic. Under strong skewness or",
        "small samples with outliers, Kruskal and Wallis's (1952) test replaces raw values with",
        "ranks, while transformations such as log(Y) stabilize variances that grow with the mean (Casella and Berger, section 11.2.1)."
      )
    )),
    shiny::p(
      class = "mb-0",
      shiny::strong(tr("Experimente: ", "Try this: ")),
      tr(
        paste(
          "escolha o cenário \"caudas pesadas t(3) homocedásticas\" e sorteie algumas amostras para observar",
          "Bartlett rejeitando variâncias que são idênticas na população; depois passe para \"assimetria positiva\" e marque",
          "a transformação log(Y) para ver a razão máx Sᵢ / mín Sᵢ cair abaixo de 2."
        ),
        paste(
          "select the \"homoscedastic heavy-tailed t(3)\" scenario and draw a few samples to watch",
          "Bartlett reject variances that are identical in the population; then switch to \"right-skewed log-normal\" and check",
          "the log(Y) transformation to watch max Sᵢ / min Sᵢ drop below 2."
        )
      )
    )
  )
}

cuidados_pressupostos_anova <- function() {
  out <- list(
    a = tr(
      paste(
        "Box (1953) demonstrou que o teste de Bartlett depende fortemente da curtose normal: sob caudas pesadas,",
        "ele rejeita H₀: σ₁² = … = σ_I² com alta frequência mesmo quando as variâncias populacionais são iguais,",
        "por isso convém acompanhar o teste da inspeção gráfica dos resíduos, que Morettin e Bussab (seção 15.5,",
        "p. 442) apresentam como alternativa ao teste."
      ),
      paste(
        "Box (1953) showed that Bartlett's test relies heavily on normal kurtosis: under heavy tails,",
        "it rejects H₀: σ₁² = … = σ_I² at high rates even when population variances are equal,",
        "so the test is best paired with graphical residual inspection, which Morettin and Bussab (section 15.5,",
        "p. 442) offer as an alternative to the test."
      )
    ),
    b = tr(
      paste(
        "Agresti e Finlay (seção 12.8, p. 401) recomendam abandonar o desvio padrão combinado Sₑ nos intervalos de",
        "confiança quando máx Sᵢ / mín Sᵢ ultrapassa 2, recorrendo a erros-padrão separados por grupo."
      ),
      paste(
        "Agresti and Finlay (section 12.8, p. 401) advise dropping the pooled standard deviation Sₑ in confidence",
        "intervals whenever max Sᵢ / min Sᵢ exceeds 2, switching to separate group standard errors."
      )
    ),
    c = tr(
      paste(
        "No Ex. 15.7 (p. 442), Morettin e Bussab imprimem M = 0,36 e M/C = 0,32; refeita a conta com as variâncias",
        "impressas no próprio exemplo, obtém-se M = 0,339 e M/C = 0,299 (com precisão dupla, K² = 0,299;",
        "valor-p = 0,9899). A decisão é a mesma."
      ),
      paste(
        "In Ex. 15.7 (p. 442), Morettin and Bussab print M = 0.36 and M/C = 0.32; redoing the computation with the",
        "variances printed in the example gives M = 0.339 and M/C = 0.299 (in full double precision, K² = 0.299;",
        "p-value = 0.9899). The decision is the same."
      )
    ),
    d = tr(
      paste(
        "Nenhuma correção algébrica salva amostras dependentes ou não probabilísticas: se os mesmos indivíduos",
        "forem medidos nos I grupos, é indispensável um modelo de medidas repetidas ou efeitos aleatórios",
        "(Agresti e Finlay, seções 12.6 e 12.8, pp. 391–395 e 401)."
      ),
      paste(
        "No algebraic correction rescues dependent or non-probability samples: if the same subjects",
        "are measured across all I groups, a repeated-measures or random-effects model is required",
        "(Agresti and Finlay, sections 12.6 and 12.8, pp. 391–395 and 401)."
      )
    )
  )
  names(out) <- c(
    tr("Bartlett e não normalidade (Box, 1953)", "Bartlett and non-normality (Box, 1953)"),
    tr("Regra prática máx Sᵢ / mín Sᵢ > 2", "Rule of thumb max Sᵢ / min Sᵢ > 2"),
    tr("Arredondamento no Ex. 15.7", "Rounding in Ex. 15.7"),
    tr("Independência é inegociável", "Independence is non-negotiable")
  )
  out
}

texto_comparacoes_anova <- function() {
  shiny::tagList(
    shiny::p(tr(
      paste(
        "Com I grupos existem c = I(I − 1)/2 pares de médias. Testar cada par isoladamente ao nível α eleva a",
        "probabilidade de cometer ao menos um erro Tipo I quando todas as médias são iguais (taxa de erro global,",
        "FWER). No Exemplo 15.5 (I = 5, gl = 15, c = 10), a probabilidade exata pela distribuição da amplitude",
        "studentizada é 25,8% (no limite normal gl → ∞ chega a 28,6%, perto do \"em torno de 29%\" citado por",
        "Morettin e Bussab na p. 440, contra 1 − 0,95¹⁰ = 40,1% se os testes fossem independentes, Problema 15.19, p. 446).",
        "A correção de Bonferroni (Morettin e Bussab, eq. 15.43, p. 440; Agresti e Finlay, seção 12.2, pp. 377–378;",
        "Casella e Berger, Ex. 11.2.9) usa nível α/c por par a partir da cota de Boole, garantindo confiança",
        "simultânea de pelo menos 1 − α ao custo de intervalos conservadores quando c é grande."
      ),
      paste(
        "With I groups there are c = I(I − 1)/2 pairs of means. Testing each pair separately at level α inflates",
        "the probability of at least one Type I error when all population means are equal (family-wise error rate,",
        "FWER). In Example 15.5 (I = 5, df = 15, c = 10), the exact probability via the Studentized range",
        "distribution is 25.8% (in the normal limit df → ∞ it reaches 28.6%, close to the \"around 29%\" noted by",
        "Morettin and Bussab on p. 440, versus 1 − 0.95¹⁰ = 40.1% if the tests were independent, Problem 15.19, p. 446).",
        "Bonferroni's adjustment (Morettin and Bussab, eq. 15.43, p. 440; Agresti and Finlay, section 12.2, pp. 377–378;",
        "Casella and Berger, Ex. 11.2.9) applies level α/c per pair via Boole's inequality, guaranteeing simultaneous",
        "confidence of at least 1 − α at the cost of conservative width when c grows."
      )
    )),
    shiny::p(tr(
      paste(
        "Para comparações exclusivamente par a par, Agresti e Finlay (seção 12.2, p. 378) e Casella e Berger",
        "(Miscellanea 11.5.2) recomendam o método HSD de Tukey, baseado na amplitude studentizada",
        "Q = máx |ȳᵢ − ȳⱼ| / (Sₑ/√n): ele calibra exatamente a FWER em amostras balanceadas e permanece conservador",
        "com tamanhos desiguais pela extensão de Tukey-Kramer (Hayter, 1984). Com I ≥ 3, seus intervalos par a par",
        "saem mais curtos que os de Scheffé e, nos níveis usuais, que os de Bonferroni; com I = 2, os métodos coincidem.",
        "Já o procedimento S de Scheffé (1953; Casella e Berger,",
        "seção 11.2.5, Teo. 11.2.10), com multiplicador M = √[(I − 1)F_{I−1,N−I;α}], protege simultaneamente",
        "infinitos contrastes lineares Σ aᵢμᵢ (Σ aᵢ = 0), legitimando a exploração pós-dados (data snooping) porque",
        "o próprio teste F global é o teste união-interseção sobre todos os contrastes (Lema 11.2.7 e Teo. 11.2.8)."
      ),
      paste(
        "For strictly pairwise comparisons, Agresti and Finlay (section 12.2, p. 378) and Casella and Berger",
        "(Miscellanea 11.5.2) recommend Tukey's HSD method, built on the Studentized range",
        "Q = max |ȳᵢ − ȳⱼ| / (Sₑ/√n): it calibrates the exact FWER in balanced designs and remains conservative",
        "for unequal group sizes via the Tukey-Kramer extension (Hayter, 1984). With I ≥ 3, its pairwise intervals",
        "are shorter than Scheffé's and, at the usual levels, than Bonferroni's; with I = 2, the methods coincide.",
        "Scheffé's (1953) S procedure (Casella and Berger,",
        "section 11.2.5, Thm. 11.2.10), using multiplier M = √[(I − 1)F_{I−1,N−I;α}], simultaneously protects",
        "all linear contrasts Σ aᵢμᵢ (Σ aᵢ = 0), legitimizing post-hoc data snooping because",
        "the global F test is itself the union-intersection test over every contrast (Lemma 11.2.7 and Thm. 11.2.8)."
      )
    )),
    shiny::p(
      class = "mb-0",
      shiny::strong(tr("Experimente: ", "Try this: ")),
      tr(
        paste(
          "com o Ex. 15.1 (idade) ativo na Aba 1, compare os multiplicadores na caixa superior",
          "(2,13 < 3,09 < 3,29 < 3,50) e observe o par 40 anos − 25 anos (diferença 14,00): ele exclui o zero sob Tukey",
          "[0,73; 27,27], mas toca o zero sob Bonferroni [−0,12; 28,12] e Scheffé [−1,02; 29,02]. Depois mude na Aba 1",
          "para as trutas de Casella e Berger e avalie o contraste Controle vs. média das três toxinas."
        ),
        paste(
          "with Ex. 15.1 (age) active on Tab 1, compare the critical multipliers in the top box",
          "(2.13 < 3.09 < 3.29 < 3.50) and inspect Age 40 − Age 25 (difference 14.00): it excludes zero under Tukey",
          "[0.73, 27.27], but crosses zero under Bonferroni [−0.12, 28.12] and Scheffé [−1.02, 29.02]. Next, switch on Tab 1",
          "to Casella and Berger's trout data and inspect the composite contrast Control vs. average of the three toxins."
        )
      )
    )
  )
}

cuidados_comparacoes_anova <- function() {
  out <- list(
    a = tr(
      paste(
        "Pelo Teorema 11.2.8 de Casella e Berger, F > F_c garante que existe ao menos um contraste linear Σ aᵢμᵢ",
        "significativo por Scheffé (o contraste maximal de Cauchy-Schwarz), mas não garante que alguma diferença",
        "simples par a par μᵢ − μⱼ seja significativa por Tukey, Bonferroni ou Scheffé."
      ),
      paste(
        "By Casella and Berger's Theorem 11.2.8, F > F_c guarantees that at least one linear contrast Σ aᵢμᵢ",
        "is significant under Scheffé (the maximal Cauchy-Schwarz contrast), yet it does not guarantee that any",
        "simple pairwise difference μᵢ − μⱼ will reach significance under Tukey, Bonferroni or Scheffé."
      )
    ),
    b = tr(
      paste(
        "No Exemplo 15.6 (p. 441), Morettin e Bussab interpolam linearmente a Tabela V para α* = 0,005 (gl = 15) e",
        "usam t* = 3,438 (margem 14,78); o quantil exato t(15; 0,9975) é 3,286 (margem 14,12), mantendo apenas",
        "20 vs. 40 anos como significativo por Bonferroni."
      ),
      paste(
        "In Example 15.6 (p. 441), Morettin and Bussab linearly interpolate Table V at α* = 0.005 (df = 15) to",
        "get t* = 3.438 (margin 14.78); the exact quantile t(15; 0.9975) is 3.286 (margin 14.12), leaving only",
        "Age 20 vs. Age 40 significant under Bonferroni."
      )
    ),
    c = tr(
      paste(
        "Escolher o maior e o menor grupo após olhar as médias amostrais e aplicar o intervalo t isolado (sem ajuste)",
        "invalida a cobertura nominal: Casella e Berger (seção 11.2.5) mostram que contrastes sugeridos pelos dados",
        "exigem Scheffé (ou Tukey, quando restritos a diferenças par a par)."
      ),
      paste(
        "Picking the highest and lowest groups after inspecting sample means and applying an unadjusted t interval",
        "invalidates nominal coverage: Casella and Berger (section 11.2.5) emphasize that data-suggested contrasts",
        "require Scheffé (or Tukey, when restricted to pairwise differences)."
      )
    ),
    d = tr(
      paste(
        "Quando apenas m contrastes específicos são definidos antes da coleta e m é pequeno, Bonferroni pode ter",
        "multiplicador t_{N−I; α/(2m)} menor que o M de Scheffé; para muitos contrastes, os intervalos de Scheffé ficam mais curtos",
        "(Casella e Berger, seções 11.2.5 e 11.3.6)."
      ),
      paste(
        "When only m specific contrasts are pre-planned before seeing the data and m is small, Bonferroni's",
        "t_{N−I; α/(2m)} multiplier can beat Scheffé's M; once m grows large, Scheffé's intervals become the shorter ones",
        "(Casella and Berger, sections 11.2.5 and 11.3.6)."
      )
    )
  )
  names(out) <- c(
    tr("F significativo sem par significativo", "Significant F without a significant pair"),
    tr("Interpolação linear no Ex. 15.6", "Linear interpolation in Ex. 15.6"),
    tr("Bisbilhotar dados (data snooping)", "Post-hoc data snooping"),
    tr("Poucos contrastes planejados vs. Scheffé", "Few planned contrasts vs. Scheffé")
  )
  out
}

texto_alem_anova <- function() {
  shiny::tagList(
    shiny::p(tr(
      paste(
        "A ANOVA clássica de efeitos fixos enfrenta uma tensão entre dois extremos não hierárquicos: estimar cada",
        "grupo isoladamente por ȳⱼ (sem pooling / no pooling), o que sofre alto ruído em grupos pequenos, ou impor H₀: θ₁ = … = θ_J",
        "e colapsar todos na média global (pooling completo / complete pooling, τ = 0), ignorando diferenças reais entre unidades.",
        "Gelman et al. (2013, seções 5.2 e 5.4, pp. 104–119) resolvem esse dilema modelando θⱼ | μ, τ ~ N(μ, τ²) sob",
        "permutabilidade (exchangeability): para τ dado, a média a posteriori θ̂ⱼ = Bⱼμ̂ + (1 − Bⱼ)ȳⱼ (Eqs. 5.17 e",
        "5.20, pp. 116–117) pondera pela precisão, com fator de encolhimento Bⱼ = σⱼ²/(σⱼ² + τ²). Dessa forma, grupos",
        "com erro-padrão σⱼ elevado (ou amostra pequena nⱼ) cedem mais peso à média populacional μ̂, enquanto grupos",
        "precisos permanecem próximos de sua média observada."
      ),
      paste(
        "Classical fixed-effects ANOVA sits between two nonhierarchical extremes: estimating each",
        "group in isolation via ȳⱼ (no pooling), which is noisy in small groups, or imposing H₀: θ₁ = … = θ_J",
        "and collapsing everyone onto the grand mean (complete pooling, τ = 0), ignoring genuine heterogeneity.",
        "Gelman et al. (2013, sections 5.2 and 5.4, pp. 104–119) resolve this tension by modeling θⱼ | μ, τ ~ N(μ, τ²) under",
        "exchangeability: given τ, the conditional posterior mean θ̂ⱼ = Bⱼμ̂ + (1 − Bⱼ)ȳⱼ (Eqs. 5.17 and",
        "5.20, pp. 116–117) weights by precision, with shrinkage factor Bⱼ = σⱼ²/(σⱼ² + τ²). Consequently, groups",
        "with large standard error σⱼ (or small sample size nⱼ) borrow more strength from μ̂, whereas precise groups",
        "stay close to their observed sample mean."
      )
    )),
    shiny::p(tr(
      paste(
        "No experimento das oito escolas (Rubin, 1981; Gelman et al., seção 5.5, Tabelas 5.2–5.3, pp. 119–123), a",
        "análise separada sugere probabilidade de 50% de a Escola A superar 28 pontos no SAT-V, ao passo que o teste",
        "clássico de homogeneidade dá χ² < 7 e estimativa de momentos τ̂²_ANOVA negativa (Eq. 5.22, p. 118). Integrar",
        "toda a distribuição marginal p(τ | y) (Eq. 5.21, p. 117) evita fixar τ = 0, preserva a incerteza sobre a",
        "heterogeneidade e reduz P(θ_A > 28 | y) para menos de 10% (4,4% na grade do app, com os dados da Tabela 5.2).",
        "Pelo ângulo frequentista, Casella e Berger (2002, Miscellanea 11.5.6) mostram que esse encolhimento ecoa o",
        "paradoxo de Stein (1956): com três ou mais médias normais, puxar as estimativas para zero já reduz o erro",
        "quadrático médio somado, e o estimador de Lindley (1962), que puxa para a média geral, faz o mesmo a partir",
        "de quatro grupos."
      ),
      paste(
        "In the eight-schools experiment (Rubin, 1981; Gelman et al., section 5.5, Tables 5.2–5.3, pp. 119–123),",
        "separate estimation assigns a 50% probability to School A exceeding 28 SAT-V points, whereas the classical",
        "homogeneity test yields χ² < 7 and a negative moment estimate τ̂²_ANOVA (Eq. 5.22, p. 118). Integrating",
        "over the full marginal posterior p(τ | y) (Eq. 5.21, p. 117) avoids fixing τ = 0, propagates uncertainty about",
        "heterogeneity and brings P(θ_A > 28 | y) below 10% (4.4% on the app's grid, using Table 5.2's data).",
        "From a frequentist standpoint, Casella and Berger (2002, Miscellanea 11.5.6) note that this shrinkage parallels",
        "Stein's (1956) paradox: with three or more normal means, pulling the estimates toward zero already lowers",
        "the summed mean squared error, and Lindley's (1962) estimator, which pulls toward the grand mean, does the",
        "same from four groups on."
      )
    )),
    shiny::p(
      class = "mb-0",
      shiny::strong(tr("Experimente: ", "Try this: ")),
      tr(
        paste(
          "nas oito escolas, mude a visualização para \"Curvas E(θⱼ | τ, y) em função de τ\" e note como",
          "a linha da Escola C (y_C = −3, mas σ_C = 16) cruza as Escolas E e F (σ = 9 e 11) quando τ diminui, exatamente",
          "como na Figura 5.6 (p. 122). Depois selecione as \"três primeiras escolas (J = 3)\", abra \"Densidade marginal",
          "p(τ | y)\" e alterne entre a priori uniforme e a Half-Cauchy(25)."
        ),
        paste(
          "on the eight schools, switch the plot to \"E(θⱼ | τ, y) curves across τ\" and watch how",
          "School C's curve (y_C = −3, but σ_C = 16) crosses Schools E and F (σ = 9 and 11) as τ decreases, matching",
          "Figure 5.6 (p. 122). Then select the \"first three schools (J = 3)\", open \"Marginal density",
          "p(τ | y)\" and toggle between the uniform prior and Half-Cauchy(25)."
        )
      )
    )
  )
}

cuidados_alem_anova <- function() {
  out <- list(
    a = tr(
      paste(
        "Substituir τ pela moda a posteriori (τ = 0 nas oito escolas) ou por τ̂²_ANOVA = (QMEntre − QMDentro)/n",
        "truncado em zero (Eq. 5.22, p. 118) usa os dados duas vezes, ignora a incerteza sobre τ e estreita",
        "artificialmente os intervalos quando QMDentro > QMEntre (Gelman et al., seções 5.1, 5.4 e 5.5, pp. 103, 118 e 122)."
      ),
      paste(
        "Plugging in the posterior mode of τ (τ = 0 in the eight schools) or τ̂²_ANOVA = (MSBetween − MSWithin)/n",
        "truncated at zero (Eq. 5.22, p. 118) uses the data twice, ignores uncertainty in τ and artificially",
        "narrows intervals whenever MSWithin > MSBetween (Gelman et al., sections 5.1, 5.4 and 5.5, pp. 103, 118 and 122)."
      )
    ),
    b = tr(
      paste(
        "Gelman (2006) e Gelman et al. (seção 5.7, pp. 128–132) alertam que p(log τ) ∝ 1 gera posteriori imprópria",
        "(massa infinita perto de τ = 0) e que inverse-gamma(ε, ε) distorce a inferência conforme ε; já a uniforme",
        "p(τ) ∝ 1 exige J ≥ 3 grupos e produz cauda direita excessiva com J pequeno, caso em que Half-Cauchy(A) é preferível."
      ),
      paste(
        "Gelman (2006) and Gelman et al. (section 5.7, pp. 128–132) warn that p(log τ) ∝ 1 yields an improper posterior",
        "(infinite mass near τ = 0) and that inverse-gamma(ε, ε) is sensitive to ε; meanwhile, the uniform",
        "p(τ) ∝ 1 requires J ≥ 3 groups and has an overly heavy right tail for small J, where Half-Cauchy(A) is preferred."
      )
    ),
    c = tr(
      paste(
        "Permutabilidade não significa que os grupos sejam iguais, e sim que nenhuma informação prévia distingue",
        "seus índices; quando há covariáveis conhecidas xⱼ por grupo, deve-se modelar permutabilidade condicional",
        "em regressão hierárquica (Gelman et al., seção 5.2, pp. 104–107)."
      ),
      paste(
        "Exchangeability does not claim groups are identical, only that no prior information distinguishes",
        "their labels; when group-level covariates xⱼ are available, conditional exchangeability via",
        "hierarchical regression should be used instead (Gelman et al., section 5.2, pp. 104–107)."
      )
    ),
    d = tr(
      paste(
        "O modelo da Seção 5.4 trata σⱼ como conhecido (razoável nas oito escolas, com mais de 30 alunos por escola,",
        "p. 119); com grupos muito pequenos, um modelo bayesiano completo também integra a incerteza sobre a variância",
        "interna σ²."
      ),
      paste(
        "Section 5.4 treats σⱼ as known (reasonable in the eight schools, each having over 30 students,",
        "p. 119); with very small within-group samples, a full hierarchical model also integrates over uncertainty",
        "in the within-group variance σ²."
      )
    )
  )
  names(out) <- c(
    tr("Armadilha de fixar τ̂ = 0 (Eq. 5.22)", "Pitfall of plugging in τ̂ = 0 (Eq. 5.22)"),
    tr("Escolha da priori para τ (Seção 5.7)", "Choosing the prior on τ (Section 5.7)"),
    tr("Permutabilidade e covariáveis", "Exchangeability and covariates"),
    tr("Incerteza sobre σⱼ em amostras mínimas", "Uncertainty in σⱼ for tiny groups")
  )
  out
}
