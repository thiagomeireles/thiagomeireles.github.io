# =============================================================================
# Script:  dados.R (cálculos puros de Comparação de duas populações)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-07
#
# Entrada:
#   - Parâmetros e opções fornecidos pelos módulos de interface
# Saída:
#   - Bases reais dos livros-texto (Agresti & Finlay Tabelas 7.1–7.9 e 12.21;
#     Cunningham Tabela 3.8) e funções puras para amostras independentes (F,
#     t combinado, t de Welch com gl fracionário e arredondado, Wilcoxon,
#     tamanho de efeito d, P(X₁ > X₂) e R²), amostras pareadas (t pareado,
#     Wilcoxon pareado e perda de precisão ao ignorar o pareamento), duas
#     proporções independentes (Z combinado, IC de Wald, Fisher exato, IC
#     ajustado +1/+1, risco relativo e razão de chances) e dependentes
#     (McNemar Z, binomial exato nos discordantes e IC pareado), além de
#     teste de permutação exato/Monte Carlo e simulação comparativa de poder
# =============================================================================

limpar_zero <- function(x, tol = 1e-12) {
  ifelse(abs(x) < tol, 0, x)
}

fmt_ic <- function(inf, sup, digitos = 3) {
  sprintf(
    tr("[%s; %s]", "[%s, %s]"),
    fmt_num(limpar_zero(inf), digitos),
    fmt_num(limpar_zero(sup), digitos)
  )
}

fmt_valor_p <- function(p, digitos = 4) {
  if (length(p) == 0 || !is.finite(p)) return("—")
  if (p < 10^(-digitos)) {
    paste0("< ", fmt_num(10^(-digitos), digitos))
  } else {
    fmt_num(p, digitos)
  }
}

fmt_rot_p <- function(p, digitos = 4) {
  if (length(p) == 0 || !is.finite(p)) return("p = —")
  if (p < 10^(-digitos)) {
    paste0("p < ", fmt_num(10^(-digitos), digitos))
  } else {
    paste0("p = ", fmt_num(p, digitos))
  }
}

fmt_sinal <- function(x, digitos = 2) {
  x <- limpar_zero(x)
  sinal <- ifelse(x > 0, "+", ifelse(x < 0, "−", ""))
  paste0(sinal, fmt_num(abs(x), digitos))
}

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

alt_para_r <- function(alt = c("bilateral", "maior", "menor")) {
  alt <- match.arg(alt)
  switch(alt, bilateral = "two.sided", maior = "greater", menor = "less")
}

# Dados completos de anorexia: Agresti & Finlay Ex. 7.7 (Tabelas 7.5, 7.6 e 12.21, p. 396; Everitt / MASS::anorexia)
dados_anorexia_af <- function() {
  cb_antes <- c(
    80.5, 84.9, 81.5, 82.6, 79.9, 88.7, 94.9, 76.3, 81.0, 80.5,
    85.0, 89.2, 81.3, 76.5, 70.0, 80.4, 83.3, 83.0, 87.7, 84.2,
    86.4, 76.5, 80.2, 87.8, 83.3, 79.7, 84.5, 80.8, 87.4
  )
  cb_depois <- c(
    82.2, 85.6, 81.4, 81.9, 76.4, 103.6, 98.4, 93.4, 73.4, 82.1,
    96.7, 95.3, 82.4, 72.5, 90.9, 71.3, 85.4, 81.6, 89.1, 83.9,
    82.7, 75.7, 82.6, 100.4, 85.2, 83.6, 84.6, 96.2, 86.7
  )
  ctrl_antes <- c(
    80.7, 89.4, 91.8, 74.0, 78.1, 88.3, 87.3, 75.1, 80.6, 78.4,
    77.6, 88.7, 81.3, 78.1, 70.5, 77.3, 85.2, 86.0, 84.1, 79.7,
    85.5, 84.4, 79.6, 77.5, 72.3, 89.0
  )
  ctrl_depois <- c(
    80.2, 80.1, 86.4, 86.3, 76.1, 78.1, 75.1, 86.7, 73.5, 84.6,
    77.4, 79.5, 89.6, 81.4, 81.8, 77.3, 84.2, 75.4, 79.5, 73.0,
    88.3, 84.7, 81.4, 81.2, 88.2, 78.8
  )
  list(
    cb = cb_depois - cb_antes,
    controle = ctrl_depois - ctrl_antes,
    cb_antes = cb_antes,
    cb_depois = cb_depois,
    ctrl_antes = ctrl_antes,
    ctrl_depois = ctrl_depois
  )
}

# Dados pareados de celular e tempo de reação (ms): Agresti & Finlay Exs. 7.5–7.6 (Tabela 7.3, p. 194; Strayer & Johnston, 2001)
dados_celular_af <- function() {
  sem_celular <- c(
    604, 556, 540, 522, 459, 544, 513, 470, 556, 531, 599, 537, 619, 536, 554, 467,
    525, 508, 529, 470, 512, 487, 515, 499, 448, 558, 589, 814, 519, 462, 521, 543
  )
  com_celular <- c(
    636, 623, 615, 672, 601, 600, 542, 554, 543, 520, 609, 559, 595, 565, 573, 554,
    626, 501, 574, 468, 578, 560, 525, 647, 456, 688, 679, 960, 558, 482, 527, 536
  )
  list(com_celular = com_celular, sem_celular = sem_celular, dif = com_celular - sem_celular)
}

# Dados de terapia cognitivo-comportamental: Cunningham Cap. 3, Tabela 3.8 (8 pessoas, 4 tratadas, C(8,4) = 70 atribuições)
dados_tcc_cunningham <- function() {
  list(
    nomes = c("Andy", "Ben", "Chad", "Daniel", "Edith", "Frank", "George", "Hank"),
    tratados = c(10, 5, 16, 3),
    controles = c(5, 7, 8, 10)
  )
}

# Dados ordinais de consumo materno de álcool e malformação: Agresti & Finlay Ex. 7.10 (Tabela 7.9, p. 207)
dados_alcool_af <- function() {
  escores <- c(0, 0.5, 1.5, 4.0, 7.0)
  ausente <- c(17066L, 14464L, 788L, 126L, 37L)
  presente <- c(48L, 38L, 5L, 1L, 1L)
  totais <- ausente + presente
  fim <- cumsum(totais)
  midranks <- (fim - totais + 1 + fim) / 2
  x_pres <- rep(escores, presente)
  x_aus <- rep(escores, ausente)
  t_eq <- stats::t.test(x_pres, x_aus, var.equal = TRUE)
  w_res <- stats::wilcox.test(x_pres, x_aus, exact = FALSE)
  list(
    escores = escores, ausente = ausente, presente = presente, totais = totais,
    midranks = midranks, media_aus = mean(x_aus), media_pres = mean(x_pres),
    t_escores = unname(t_eq$statistic), p_t_escores = t_eq$p.value,
    p_wilcox_midranks = w_res$p.value
  )
}

prob_superioridade <- function(x, y) {
  mean(outer(x, y, ">") + 0.5 * outer(x, y, "=="))
}

r2_dois_grupos <- function(x, y) {
  todos <- c(x, y)
  var_tot <- mean((todos - mean(todos))^2)
  if (var_tot <= 0) return(0)
  var_x <- mean((x - mean(x))^2)
  var_y <- mean((y - mean(y))^2)
  var_barra <- (length(x) * var_x + length(y) * var_y) / length(todos)
  limpar_zero(1 - var_barra / var_tot)
}

# Aba 1: Presets, geração padronizada e cálculos para amostras independentes
presets_independentes <- function() {
  list(
    af_7_7 = list(
      rotulo = tr(
        "Agresti & Finlay Ex. 7.7: terapia vs. controle na anorexia (dados reais, n₁ = 29, n₂ = 26)",
        "Agresti & Finlay Ex. 7.7: therapy vs. control in anorexia (real data, n₁ = 29, n₂ = 26)"
      ),
      fonte = "anorexia", forma = "normal", alt = "bilateral", alpha = 0.05,
      diff_mu = 3.5, sd1 = 7.5, sd2 = 7.5, n1 = 29L, n2 = 26L,
      m1_res = 3.01, s1_res = 7.31, n1_res = 29L, m2_res = -0.45, s2_res = 7.99, n2_res = 26L,
      nota = tr(
        "Ex. 7.7 (seções 7.5 e 7.7, Tabelas 7.5, 7.6 e 12.21, pp. 198–200, 206 e 396): variação de peso (lb) em meninas com anorexia sob terapia cognitivo-comportamental (n₁ = 29, x̄₁ = 3,01, s₁ = 7,31) vs. controle (n₂ = 26, x̄₂ = −0,45, s₂ = 7,99). Com desvios parecidos, t combinado (1,68, gl = 53, valor-p = 0,0996) e t de Welch (1,67, gl = 50,97; 51 pela regra de arredondamento de Morettin e Bussab, p. 371; 50 truncado no SPSS da Tabela 7.6; valor-p = 0,1015) praticamente coincidem, assim como Wilcoxon (valor-p = 0,1111) e P̂(X₁ > X₂) = 0,626 (0,63 no livro).",
        "Ex. 7.7 (sections 7.5 and 7.7, Tables 7.5, 7.6 and 12.21, pp. 198–200, 206 and 396): weight change (lb) in girls with anorexia under cognitive behavioral therapy (n₁ = 29, x̄₁ = 3.01, s₁ = 7.31) vs. control (n₂ = 26, x̄₂ = −0.45, s₂ = 7.99). With similar spread, pooled t (1.68, df = 53, p-value = 0.0996) and Welch's t (1.67, df = 50.97; 51 under Morettin and Bussab's rounding rule, p. 371; 50 truncated in SPSS Table 7.6; p-value = 0.1015) nearly match, alongside Wilcoxon (p-value = 0.1111) and P̂(X₁ > X₂) = 0.626 (0.63 in the book)."
      )
    ),
    af_7_3 = list(
      rotulo = tr(
        "Agresti & Finlay Exs. 7.3–7.4: trabalho doméstico mulheres vs. homens (resumos, n₁ ≠ n₂, s₂ = 2s₁)",
        "Agresti & Finlay Exs. 7.3–7.4: housework time women vs. men (summaries, n₁ ≠ n₂, s₂ = 2s₁)"
      ),
      fonte = "resumo", forma = "normal", alt = "bilateral", alpha = 0.05,
      diff_mu = 14, sd1 = 16, sd2 = 32, n1 = 25L, n2 = 25L,
      m1_res = 37, s1_res = 16, n1_res = 733L, m2_res = 23, s2_res = 32, n2_res = 1219L,
      nota = tr(
        "Exs. 7.3–7.4 (seções 7.1 e 7.3, Tabela 7.1, pp. 183 e 191–193): minutos diários cozinhando e lavando louça na Grã-Bretanha (mulheres: n₁ = 733, x̄₁ = 37, s₁ = 16; homens: n₂ = 1.219, x̄₂ = 23, s₂ = 32; no livro, μ₁ = homens e μ₂ = mulheres). Como s₂ = 2s₁ e o grupo maior é mais disperso, o erro padrão de Welch (1,09, t = 12,84, gl = 1.896,0, IC 95% [11,86; 16,14]) é menor que o combinado (1,27, t = 11,04), pois S_p = 27,12 puxa para cima a variância atribuída ao grupo menor.",
        "Exs. 7.3–7.4 (sections 7.1 and 7.3, Table 7.1, pp. 183 and 191–193): daily minutes spent cooking and washing up in Britain (women: n₁ = 733, x̄₁ = 37, s₁ = 16; men: n₂ = 1,219, x̄₂ = 23, s₂ = 32; in the book, μ₁ = men and μ₂ = women). Because s₂ = 2s₁ and the larger group is more variable, Welch's standard error (1.09, t = 12.84, df = 1,896.0, 95% CI [11.86, 16.14]) is smaller than the pooled SE (1.27, t = 11.04), since S_p = 27.12 inflates the variance assigned to the smaller group."
      )
    ),
    sim_homoced = list(
      rotulo = tr(
        "Simulação: normais homocedásticas e balanceadas (n₁ = n₂ = 25, σ₁ = σ₂ = 5)",
        "Simulation: balanced homoscedastic normals (n₁ = n₂ = 25, σ₁ = σ₂ = 5)"
      ),
      fonte = "sim", forma = "normal", alt = "bilateral", alpha = 0.05,
      diff_mu = 3, sd1 = 5, sd2 = 5, n1 = 25L, n2 = 25L,
      m1_res = 37, s1_res = 16, n1_res = 733L, m2_res = 23, s2_res = 32, n2_res = 1219L,
      nota = tr(
        "Com tamanhos iguais (n₁ = n₂ = 25), as estatísticas t combinada e de Welch são algebricamente idênticas (Agresti e Finlay, seção 7.5, p. 199); diferem apenas nos graus de liberdade quando S₁ ≠ S₂.",
        "With equal sample sizes (n₁ = n₂ = 25), the pooled and Welch t statistics are algebraically identical (Agresti and Finlay, section 7.5, p. 199); they differ only in degrees of freedom when S₁ ≠ S₂."
      )
    ),
    sim_behrens = list(
      rotulo = tr(
        "Simulação: Behrens-Fisher desbalanceado sob H₀ (n₁ = 12, σ₁ = 12 vs. n₂ = 48, σ₂ = 3)",
        "Simulation: unbalanced Behrens-Fisher under H₀ (n₁ = 12, σ₁ = 12 vs. n₂ = 48, σ₂ = 3)"
      ),
      fonte = "sim", forma = "normal", alt = "bilateral", alpha = 0.05,
      diff_mu = 0, sd1 = 12, sd2 = 3, n1 = 12L, n2 = 48L,
      m1_res = 37, s1_res = 16, n1_res = 733L, m2_res = 23, s2_res = 32, n2_res = 1219L,
      nota = tr(
        "Quando o grupo menor tem desvio padrão muito maior (σ₁ = 4σ₂ com n₁ = 12 e n₂ = 48), S_p é dominado pelo grupo maior e subestima drasticamente o erro padrão da diferença, inflando falsos positivos no t combinado sob H₀: μ₁ = μ₂. O t de Welch usa variâncias separadas e reduz os graus de liberdade para perto de n₁ − 1 = 11.",
        "When the smaller group has a much larger SD (σ₁ = 4σ₂ with n₁ = 12 and n₂ = 48), S_p is dominated by the larger group and severely underestimates the standard error of the difference, inflating false positives in pooled t under H₀: μ₁ = μ₂. Welch's t uses separate variances and pulls df down toward n₁ − 1 = 11."
      )
    ),
    sim_assim = list(
      rotulo = tr(
        "Simulação: exponenciais deslocadas com σ₁ = σ₂ (assimetria e falha do teste F)",
        "Simulation: shifted exponentials with σ₁ = σ₂ (skewness and F-test sensitivity)"
      ),
      fonte = "sim", forma = "exponencial", alt = "bilateral", alpha = 0.05,
      diff_mu = 4, sd1 = 8, sd2 = 8, n1 = 25L, n2 = 25L,
      m1_res = 37, s1_res = 16, n1_res = 733L, m2_res = 23, s2_res = 32, n2_res = 1219L,
      nota = tr(
        "Sob cauda direita forte, o teste F, que pressupõe populações normais (Morettin e Bussab, seção 13.2, p. 365), costuma acusar variâncias diferentes mesmo com σ₁ = σ₂ = 8 (Agresti e Finlay, seção 7.5, p. 200), enquanto o teste de Wilcoxon, três vezes mais eficiente que o t sob populações exponenciais (Morettin e Bussab, seção 13.3.2, p. 381), costuma alcançar menor valor-p que o teste t.",
        "Under strong right skewness, the F test, which assumes normal populations (Morettin and Bussab, section 13.2, p. 365), often flags unequal variances even with σ₁ = σ₂ = 8 (Agresti and Finlay, section 7.5, p. 200), whereas Wilcoxon's rank-sum test, three times as efficient as t for exponential populations (Morettin and Bussab, section 13.3.2, p. 381), typically achieves a smaller p-value than the t test."
      )
    ),
    livre = list(
      rotulo = tr("Parâmetros livres", "Custom parameters"),
      fonte = "sim", forma = "normal", alt = "bilateral", alpha = 0.05,
      diff_mu = 3, sd1 = 5, sd2 = 5, n1 = 25L, n2 = 25L,
      m1_res = 37, s1_res = 16, n1_res = 733L, m2_res = 23, s2_res = 32, n2_res = 1219L,
      nota = NULL
    )
  )
}

gerar_vetor_padronizado <- function(n, forma = c("normal", "exponencial", "contaminada")) {
  forma <- match.arg(forma)
  switch(
    forma,
    normal = stats::rnorm(n),
    exponencial = stats::rexp(n, rate = 1) - 1,
    contaminada = {
      ind_out <- stats::rbinom(n, size = 1L, prob = 0.10)
      sd_draw <- ifelse(ind_out == 1L, 7, 1)
      stats::rnorm(n, mean = 0, sd = sd_draw) / sqrt(0.90 + 0.10 * 49)
    }
  )
}

gerar_base_indep <- function(forma = c("normal", "exponencial", "contaminada"), n_max = 120L) {
  forma <- match.arg(forma)
  n_max <- as.integer(n_max)
  list(
    forma = forma,
    z1 = gerar_vetor_padronizado(n_max, forma),
    z2 = gerar_vetor_padronizado(n_max, forma)
  )
}

calcular_indep_resumos <- function(m1, s1, n1, m2, s2, n2, alt = c("bilateral", "maior", "menor"), alpha = 0.05) {
  alt <- match.arg(alt)
  n1 <- as.integer(n1)
  n2 <- as.integer(n2)
  dif <- m1 - m2

  # Teste F de igualdade de variâncias: F = S1^2 / S2^2 ~ F(n1 - 1, n2 - 1). Sempre bilateral:
  # a alternativa escolhida na interface é para μ1 − μ2, não para σ1² vs. σ2²
  gl_f1 <- n1 - 1L
  gl_f2 <- n2 - 1L
  f_stat <- (s1^2) / (s2^2)
  p_f <- min(1, 2 * min(stats::pf(f_stat, gl_f1, gl_f2), stats::pf(f_stat, gl_f1, gl_f2, lower.tail = FALSE)))
  ic_f <- c(
    f_stat / stats::qf(1 - alpha / 2, gl_f1, gl_f2),
    f_stat / stats::qf(alpha / 2, gl_f1, gl_f2)
  )

  # Teste t combinado (variâncias iguais, Morettin & Bussab 13.3.1; Agresti & Finlay 7.5)
  gl_eq <- n1 + n2 - 2L
  s_p <- sqrt(((n1 - 1L) * s1^2 + (n2 - 1L) * s2^2) / gl_eq)
  ep_eq <- s_p * sqrt(1 / n1 + 1 / n2)
  t_eq <- dif / ep_eq
  p_eq <- switch(
    alt,
    bilateral = 2 * stats::pt(-abs(t_eq), df = gl_eq),
    maior = stats::pt(t_eq, df = gl_eq, lower.tail = FALSE),
    menor = stats::pt(t_eq, df = gl_eq)
  )
  ic_eq <- dif + c(-1, 1) * stats::qt(1 - alpha / 2, df = gl_eq) * ep_eq
  lim_eq <- if (identical(alt, "maior")) {
    c(dif - stats::qt(1 - alpha, df = gl_eq) * ep_eq, Inf)
  } else if (identical(alt, "menor")) {
    c(-Inf, dif + stats::qt(1 - alpha, df = gl_eq) * ep_eq)
  } else {
    NULL
  }

  # Teste t de Welch-Satterthwaite (Morettin & Bussab eq. 13.14; Agresti & Finlay 7.3)
  a_w <- s1^2 / n1
  b_w <- s2^2 / n2
  ep_we <- sqrt(a_w + b_w)
  gl_we <- (a_w + b_w)^2 / (a_w^2 / (n1 - 1L) + b_w^2 / (n2 - 1L))
  gl_we_mb <- max(1L, as.integer(round(gl_we)))
  t_we <- dif / ep_we
  p_we <- switch(
    alt,
    bilateral = 2 * stats::pt(-abs(t_we), df = gl_we),
    maior = stats::pt(t_we, df = gl_we, lower.tail = FALSE),
    menor = stats::pt(t_we, df = gl_we)
  )
  p_we_mb <- switch(
    alt,
    bilateral = 2 * stats::pt(-abs(t_we), df = gl_we_mb),
    maior = stats::pt(t_we, df = gl_we_mb, lower.tail = FALSE),
    menor = stats::pt(t_we, df = gl_we_mb)
  )
  ic_we <- dif + c(-1, 1) * stats::qt(1 - alpha / 2, df = gl_we) * ep_we
  lim_we <- if (identical(alt, "maior")) {
    c(dif - stats::qt(1 - alpha, df = gl_we) * ep_we, Inf)
  } else if (identical(alt, "menor")) {
    c(-Inf, dif + stats::qt(1 - alpha, df = gl_we) * ep_we)
  } else {
    NULL
  }

  razao_dp <- max(s1, s2) / min(s1, s2)
  d_cohen <- dif / s_p

  list(
    tem_brutos = FALSE, x = NULL, y = NULL,
    m1 = m1, s1 = s1, n1 = n1, m2 = m2, s2 = s2, n2 = n2,
    dif = dif, alt = alt, alpha = alpha,
    f_stat = f_stat, gl_f = c(gl_f1, gl_f2), p_f = p_f, ic_f = ic_f,
    s_p = s_p, ep_eq = ep_eq, t_eq = t_eq, gl_eq = gl_eq, p_eq = p_eq, ic_eq = ic_eq, lim_eq = lim_eq,
    ep_we = ep_we, t_we = t_we, gl_we = gl_we, gl_we_mb = gl_we_mb, p_we = p_we, p_we_mb = p_we_mb,
    ic_we = ic_we, lim_we = lim_we, re_welch = p_we <= alpha,
    d_cohen = d_cohen, razao_dp = razao_dp, alerta_dp = razao_dp >= 2,
    w_stat = NA_real_, p_wilcox = NA_real_, ic_wilcox = c(NA_real_, NA_real_),
    est_hl = NA_real_, p_sup = NA_real_, r2_desc = NA_real_
  )
}

calcular_indep_amostras <- function(x, y, alt = c("bilateral", "maior", "menor"), alpha = 0.05) {
  alt <- match.arg(alt)
  res <- calcular_indep_resumos(
    m1 = mean(x), s1 = stats::sd(x), n1 = length(x),
    m2 = mean(y), s2 = stats::sd(y), n2 = length(y),
    alt = alt, alpha = alpha
  )
  w_res <- suppressWarnings(stats::wilcox.test(
    x, y,
    alternative = alt_para_r(alt),
    conf.int = TRUE, conf.level = 1 - alpha, exact = FALSE
  ))
  w_bi <- if (identical(alt, "bilateral")) {
    w_res
  } else {
    suppressWarnings(stats::wilcox.test(x, y, conf.int = TRUE, conf.level = 1 - alpha, exact = FALSE))
  }

  res$tem_brutos <- TRUE
  res$x <- x
  res$y <- y
  res$w_stat <- unname(w_res$statistic)
  res$p_wilcox <- w_res$p.value
  res$ic_wilcox <- as.numeric(w_bi$conf.int)
  res$est_hl <- unname(w_bi$estimate)
  res$p_sup <- prob_superioridade(x, y)
  res$r2_desc <- r2_dois_grupos(x, y)
  res
}

construir_amostras_indep <- function(base_z, n1 = 25L, n2 = 25L, diff_mu = 3, sd1 = 5, sd2 = 5, mu_base = 50) {
  n1 <- min(max(3L, as.integer(n1)), length(base_z$z1))
  n2 <- min(max(3L, as.integer(n2)), length(base_z$z2))
  list(
    x = mu_base + diff_mu + sd1 * base_z$z1[seq_len(n1)],
    y = mu_base + sd2 * base_z$z2[seq_len(n2)]
  )
}

# Aba 2: Presets, geração bivariada padronizada e cálculos para amostras pareadas
presets_pareadas <- function() {
  list(
    af_7_5 = list(
      rotulo = tr(
        "Agresti & Finlay Exs. 7.5–7.6: celular e tempo de reação (32 pares reais, r = 0,81)",
        "Agresti & Finlay Exs. 7.5–7.6: cell phone and reaction time (32 real pairs, r = 0.81)"
      ),
      fonte = "celular", alt = "bilateral", alpha = 0.05,
      diff_par = 2.5, corr_par = 0.80, sd_par = 6, n_par = 25L, outlier_comum = FALSE,
      nota = tr(
        "Exs. 7.5–7.6 (seção 7.4, Tabelas 7.3 e 7.4, pp. 193–197; Strayer & Johnston, 2001): tempo médio de reação (ms) de 32 universitários num simulador com celular (585,19 ms) e sem celular (534,56 ms). A correlação entre os tempos de cada aluno (r = 0,81) reduz o erro padrão de 19,73 ms (19,7 no livro, se analisados como independentes) para 9,28 ms (t = 5,46, gl = 31, IC 95% [31,70; 69,55]). O aluno 28 é ponto exterior nas duas condições (814 e 960 ms), mas sua diferença (146 ms) não distorce a amostra de Dᵢ.",
        "Exs. 7.5–7.6 (section 7.4, Tables 7.3 and 7.4, pp. 193–197; Strayer & Johnston, 2001): mean reaction time (ms) of 32 students in a driving simulator with a cell phone (585.19 ms) vs. without (534.56 ms). Strong within-driver correlation (r = 0.81) cuts the standard error from 19.73 ms (19.7 in the book, if treated as independent) to 9.28 ms (t = 5.46, df = 31, 95% CI [31.70, 69.55]). Student 28 is an outlier in both conditions (814 and 960 ms), yet their difference (146 ms) does not distort Dᵢ."
      )
    ),
    sim_alta_corr = list(
      rotulo = tr(
        "Simulação: alta correlação intrapar (ρ = 0,85, δ = 2,5, n = 25)",
        "Simulation: strong within-pair correlation (ρ = 0.85, δ = 2.5, n = 25)"
      ),
      fonte = "sim", alt = "bilateral", alpha = 0.05,
      diff_par = 2.5, corr_par = 0.85, sd_par = 6, n_par = 25L, outlier_comum = FALSE,
      nota = tr(
        "Com ρ = 0,85, a variância das diferenças cai a Var(X − Y) = 2σ²(1 − ρ) = 0,30σ², reduzindo o erro padrão em cerca de 61% frente a amostras independentes de mesma dispersão marginal.",
        "With ρ = 0.85, the variance of differences drops to Var(X − Y) = 2σ²(1 − ρ) = 0.30σ², shrinking the standard error by roughly 61% relative to independent samples with the same marginal spread."
      )
    ),
    sim_sem_corr = list(
      rotulo = tr(
        "Simulação: pares sem correlação (ρ = 0,00, δ = 2,5, n = 25)",
        "Simulation: uncorrelated pairs (ρ = 0.00, δ = 2.5, n = 25)"
      ),
      fonte = "sim", alt = "bilateral", alpha = 0.05,
      diff_par = 2.5, corr_par = 0.00, sd_par = 6, n_par = 25L, outlier_comum = FALSE,
      nota = tr(
        "Quando ρ = 0, Var(X − Y) = σ₁² + σ₂² não encolhe e o pareamento ainda custa graus de liberdade (n − 1 = 24 em vez de 2n − 2 = 48): só vale parear quando os blocos ou indivíduos geram correlação positiva.",
        "When ρ = 0, Var(X − Y) = σ₁² + σ₂² does not shrink and pairing costs degrees of freedom (n − 1 = 24 instead of 2n − 2 = 48): pairing pays off only when blocks or subjects induce positive correlation."
      )
    ),
    sim_heterog = list(
      rotulo = tr(
        "Simulação: efeito fixo extremo em uma unidade (heterogeneidade aᵢ cancelada em Dᵢ)",
        "Simulation: extreme unit fixed effect (heterogeneity aᵢ canceled out in Dᵢ)"
      ),
      fonte = "sim", alt = "bilateral", alpha = 0.05,
      diff_par = 2.5, corr_par = 0.75, sd_par = 5, n_par = 25L, outlier_comum = TRUE,
      nota = tr(
        "Uma unidade com nível basal muito elevado (efeito fixo aᵢ = 7σ somado a Xᵢ e a Yᵢ, como o efeito não observado aᵢ da eq. 13.13 de Wooldridge, seção 13.3, p. 459) infla S_X e S_Y e arruína o teste independente, mas se anula exatamente em Dᵢ = Xᵢ − Yᵢ, como na equação em primeiras diferenças (eq. 13.17, p. 461).",
        "A unit with a very high baseline level (fixed effect aᵢ = 7σ added to both Xᵢ and Yᵢ, like the unobserved effect aᵢ in Wooldridge's eq. 13.13, section 13.3, p. 459) inflates S_X and S_Y and ruins the independent test, yet cancels out exactly in Dᵢ = Xᵢ − Yᵢ, as in the first-differenced equation (eq. 13.17, p. 461)."
      )
    ),
    livre = list(
      rotulo = tr("Parâmetros livres", "Custom parameters"),
      fonte = "sim", alt = "bilateral", alpha = 0.05,
      diff_par = 2.5, corr_par = 0.80, sd_par = 6, n_par = 25L, outlier_comum = FALSE,
      nota = NULL
    )
  )
}

gerar_base_pareada <- function(n_max = 80L) {
  n_max <- as.integer(n_max)
  list(z1 = stats::rnorm(n_max), z2 = stats::rnorm(n_max))
}

construir_pares_sim <- function(base_z, n = 25L, diff_mu = 2.5, corr_pares = 0.80, sd_par = 6, outlier_comum = FALSE) {
  n <- min(max(4L, as.integer(n)), length(base_z$z1))
  z1 <- base_z$z1[seq_len(n)]
  z2 <- base_z$z2[seq_len(n)]
  y <- 50 + sd_par * z1
  x <- 50 + diff_mu + sd_par * (corr_pares * z1 + sqrt(max(0, 1 - corr_pares^2)) * z2)
  if (isTRUE(outlier_comum)) {
    choque <- 7 * sd_par
    y[1L] <- y[1L] + choque
    x[1L] <- x[1L] + choque
  }
  list(x = x, y = y)
}

calcular_pareado <- function(x, y, alt = c("bilateral", "maior", "menor"), alpha = 0.05) {
  alt <- match.arg(alt)
  alt_r <- alt_para_r(alt)
  d <- x - y
  n <- length(d)

  t_par <- stats::t.test(x, y, paired = TRUE, alternative = alt_r, conf.level = 1 - alpha)
  t_par_bi <- if (identical(alt, "bilateral")) t_par else stats::t.test(x, y, paired = TRUE, conf.level = 1 - alpha)

  t_ind <- stats::t.test(x, y, paired = FALSE, var.equal = FALSE, alternative = alt_r, conf.level = 1 - alpha)
  t_ind_bi <- if (identical(alt, "bilateral")) t_ind else stats::t.test(x, y, paired = FALSE, var.equal = FALSE, conf.level = 1 - alpha)

  w_par <- suppressWarnings(stats::wilcox.test(
    x, y, paired = TRUE, alternative = alt_r,
    conf.int = TRUE, conf.level = 1 - alpha, exact = FALSE
  ))
  w_par_bi <- if (identical(alt, "bilateral")) {
    w_par
  } else {
    suppressWarnings(stats::wilcox.test(x, y, paired = TRUE, conf.int = TRUE, conf.level = 1 - alpha, exact = FALSE))
  }

  r_cor <- if (stats::sd(x) > 0 && stats::sd(y) > 0) stats::cor(x, y) else 0
  ep_par <- t_par$stderr
  ep_ind <- t_ind$stderr

  list(
    x = x, y = y, d = d, n = n, alt = alt, alpha = alpha,
    m_x = mean(x), sd_x = stats::sd(x), m_y = mean(y), sd_y = stats::sd(y),
    m_d = mean(d), sd_d = stats::sd(d), r_cor = r_cor,
    ep_par = ep_par, t_par_stat = unname(t_par$statistic), gl_par = n - 1L,
    p_par = t_par$p.value, ic_par = as.numeric(t_par_bi$conf.int),
    lim_par = if (!identical(alt, "bilateral")) as.numeric(t_par$conf.int) else NULL,
    ep_ind = ep_ind, t_ind_stat = unname(t_ind$statistic), gl_ind = unname(t_ind$parameter),
    p_ind = t_ind$p.value, ic_ind = as.numeric(t_ind_bi$conf.int),
    w_stat = unname(w_par$statistic), p_wilcox = w_par$p.value,
    ic_wilcox = as.numeric(w_par_bi$conf.int),
    reducao_ep = 1 - ep_par / ep_ind,
    rejeita_par = t_par$p.value <= alpha,
    rejeita_ind = t_ind$p.value <= alpha
  )
}

# Aba 3: Presets e cálculos para duas proporções (independentes e McNemar)
presets_proporcoes_2 <- function() {
  list(
    af_7_1 = list(
      rotulo = tr(
        "Agresti & Finlay Exs. 7.1–7.2: oração em cirurgia cardíaca (independentes, n₁ = 597, n₂ = 604)",
        "Agresti & Finlay Exs. 7.1–7.2: prayer in heart surgery (independent, n₁ = 597, n₂ = 604)"
      ),
      desenho = "indep", alt = "bilateral", alpha = 0.05,
      k1 = 304L, n1 = 597L, k2 = 315L, n2 = 604L,
      n11 = 1921L, n12 = 58L, n21 = 16L, n22 = 5L,
      nota = tr(
        "Exs. 7.1–7.2 (seção 7.2, Tabela 7.2, pp. 187–190; Benson et al., 2006): complicações pós-operatórias sem oração (grupo 1 do app = π₂ do livro: 304/597 = 0,5092) vs. com oração (grupo 2 do app = π₁ do livro: 315/604 = 0,5215); assim p₁ − p₂ = −0,0123 reproduz a estimativa π̂₂ − π̂₁ = −0,013 do livro. Com p̂ combinado = 0,5154, ep₀ = 0,0288 e Z = −0,43 (valor-p = 0,6695); o IC 95% de Wald [−0,069; 0,044] contém 0.",
        "Exs. 7.1–7.2 (section 7.2, Table 7.2, pp. 187–190; Benson et al., 2006): postoperative complications without prayer (app group 1 = book's π₂: 304/597 = 0.5092) vs. with prayer (app group 2 = book's π₁: 315/604 = 0.5215), so p₁ − p₂ = −0.0123 reproduces the book's π̂₂ − π̂₁ = −0.013. With pooled p̂ = 0.5154, se₀ = 0.0288 and Z = −0.43 (p-value = 0.6695); the 95% Wald CI [−0.069, 0.044] includes 0."
      )
    ),
    af_7_9 = list(
      rotulo = tr(
        "Agresti & Finlay Ex. 7.9: HIV e tentativa de suicídio (amostra pequena, Fisher exato, >)",
        "Agresti & Finlay Ex. 7.9: HIV and suicide attempt (small sample, Fisher exact, >)"
      ),
      desenho = "indep", alt = "maior", alpha = 0.05,
      k1 = 10L, n1 = 28L, k2 = 1L, n2 = 23L,
      n11 = 1921L, n12 = 58L, n21 = 16L, n22 = 5L,
      nota = tr(
        "Ex. 7.9 (seção 7.6, Tabela 7.8, pp. 203–205): tentativa de suicídio em pessoas HIV+ (10/28 = 0,3571) vs. HIV− (1/23 = 0,0435). Como há célula com contagem 1 (< 5), a decisão segue o teste exato de Fisher hipergeométrico: valor-p unilateral = 0,0068 e bilateral = 0,0075 (não é o dobro de 0,0068 porque a hipergeométrica em geral não é simétrica). O IC 95% ajustado (+1 sucesso e +1 fracasso por grupo) dá ep = 0,1034 e [0,084; 0,489] ([0,08; 0,49] no livro).",
        "Ex. 7.9 (section 7.6, Table 7.8, pp. 203–205): suicide attempt among HIV+ (10/28 = 0.3571) vs. HIV− (1/23 = 0.0435) subjects. Because one cell count is 1 (< 5), the decision uses Fisher's exact hypergeometric test: one-sided p-value = 0.0068 and two-sided = 0.0075 (not 2 × 0.0068 because the hypergeometric distribution is generally not symmetric). The adjusted (+1/+1 per sample) 95% CI gives se = 0.1034 and [0.084, 0.489] ([0.08, 0.49] in the book)."
      )
    ),
    af_7_1_rr = list(
      rotulo = tr(
        "Agresti & Finlay seção 7.1: homicídios por arma EUA vs. Grã-Bretanha (eventos raros, RR = 48)",
        "Agresti & Finlay section 7.1: firearm homicides US vs. Britain (rare events, RR = 48)"
      ),
      desenho = "indep", alt = "bilateral", alpha = 0.05,
      k1 = 624L, n1 = 10000000L, k2 = 13L, n2 = 10000000L,
      n11 = 1921L, n12 = 58L, n21 = 16L, n22 = 5L,
      nota = tr(
        "Seção 7.1 (p. 186): taxas anuais de 62,4 vs. 1,3 por milhão (0,0000624 vs. 0,0000013, ilustradas aqui em coortes de 10 milhões). A diferença absoluta p̂₁ − p̂₂ = +0,0000611 parece minúscula perto de zero, mas o risco relativo p̂₁/p̂₂ = 48,0 revela que a taxa nos EUA é 48 vezes a britânica.",
        "Section 7.1 (p. 186): annual rates of 62.4 vs. 1.3 per million (0.0000624 vs. 0.0000013, illustrated here in cohorts of 10 million). The absolute difference p̂₁ − p̂₂ = +0.0000611 looks tiny near zero, whereas the relative risk p̂₁/p̂₂ = 48.0 shows the US rate is 48 times the British rate."
      )
    ),
    af_7_8 = list(
      rotulo = tr(
        "Agresti & Finlay Ex. 7.8: reconhecimento de fala GMDS vs. CDHMM (2.000 palavras pareadas, McNemar)",
        "Agresti & Finlay Ex. 7.8: speech recognition GMDS vs. CDHMM (2,000 paired words, McNemar)"
      ),
      desenho = "mcnemar", alt = "bilateral", alpha = 0.05,
      k1 = 304L, n1 = 597L, k2 = 315L, n2 = 604L,
      n11 = 1921L, n12 = 58L, n21 = 16L, n22 = 5L,
      nota = tr(
        "Ex. 7.8 (seção 7.6, Tabela 7.7, pp. 201–203): os dois sistemas avaliaram as mesmas 2.000 palavras (p̂₁ = 0,9895 vs. p̂₂ = 0,9685; diferença +0,0210). Só as 58 + 16 = 74 palavras discordantes carregam informação sobre a diferença: Z de McNemar = (58 − 16)/√74 = 4,88 (χ² = 23,84, valor-p < 0,0001) e IC 95% dependente [0,013; 0,029] (ep = 0,0043).",
        "Ex. 7.8 (section 7.6, Table 7.7, pp. 201–203): both systems evaluated the same 2,000 words (p̂₁ = 0.9895 vs. p̂₂ = 0.9685; difference +0.0210). Only the 58 + 16 = 74 discordant words carry information on the difference: McNemar's Z = (58 − 16)/√74 = 4.88 (χ² = 23.84, p-value < 0.0001) and dependent 95% CI [0.013, 0.029] (se = 0.0043)."
      )
    ),
    livre = list(
      rotulo = tr("Parâmetros livres", "Custom parameters"),
      desenho = "indep", alt = "bilateral", alpha = 0.05,
      k1 = 42L, n1 = 80L, k2 = 26L, n2 = 80L,
      n11 = 1921L, n12 = 58L, n21 = 16L, n22 = 5L,
      nota = NULL
    )
  )
}

calcular_duas_prop_indep <- function(k1 = 38L, n1 = 80L, k2 = 26L, n2 = 80L, alt = c("bilateral", "maior", "menor"), alpha = 0.05) {
  alt <- match.arg(alt)
  k1 <- as.numeric(k1); n1 <- as.numeric(n1)
  k2 <- as.numeric(k2); n2 <- as.numeric(n2)

  p1 <- k1 / n1
  p2 <- k2 / n2
  dif <- p1 - p2
  p_comb <- (k1 + k2) / (n1 + n2)

  # Teste Z com proporção combinada sob H0: p1 = p2 (Morettin & Bussab 13.5; Agresti & Finlay 7.2)
  ep_h0 <- sqrt(p_comb * (1 - p_comb) * (1 / n1 + 1 / n2))
  z <- if (ep_h0 > 0) dif / ep_h0 else 0
  valor_p_z <- switch(
    alt,
    bilateral = 2 * stats::pnorm(-abs(z)),
    maior = stats::pnorm(z, lower.tail = FALSE),
    menor = stats::pnorm(z)
  )

  # IC de Wald (variâncias separadas) e IC ajustado (+1 sucesso e +1 fracasso por amostra, seção 7.6)
  ep_ic <- sqrt(p1 * (1 - p1) / n1 + p2 * (1 - p2) / n2)
  z_crit <- stats::qnorm(1 - alpha / 2)
  ic <- dif + c(-1, 1) * z_crit * ep_ic
  lim_unilateral <- if (identical(alt, "maior")) {
    c(dif - stats::qnorm(1 - alpha) * ep_ic, 1)
  } else if (identical(alt, "menor")) {
    c(-1, dif + stats::qnorm(1 - alpha) * ep_ic)
  } else {
    NULL
  }

  p1_aj <- (k1 + 1) / (n1 + 2)
  p2_aj <- (k2 + 1) / (n2 + 2)
  dif_aj <- p1_aj - p2_aj
  ep_aj <- sqrt(p1_aj * (1 - p1_aj) / (n1 + 2) + p2_aj * (1 - p2_aj) / (n2 + 2))
  ic_aj <- dif_aj + c(-1, 1) * z_crit * ep_aj

  # Teste exato de Fisher condicionado em S = k1 + k2 (Casella & Berger Ex. 8.3.30; Agresti & Finlay 7.6)
  # Em tabelas 2 × 2, fisher.test() usa a hipergeométrica direto e é instantâneo mesmo com n = 2 × 10⁷
  tab <- matrix(c(k1, k2, n1 - k1, n2 - k2), nrow = 2)
  valor_p_fisher <- stats::fisher.test(tab, alternative = alt_para_r(alt))$p.value
  valor_p_fisher_bi <- stats::fisher.test(tab, alternative = "two.sided")$p.value

  min_cel <- min(k1, n1 - k1, k2, n2 - k2)
  regra_ic_10 <- min_cel >= 10
  regra_z_5 <- min_cel >= 5
  usa_fisher <- !regra_z_5
  valor_p_decisao <- if (usa_fisher) valor_p_fisher else valor_p_z

  rr <- if (p2 > 0) p1 / p2 else NA_real_
  or_est <- if (k2 > 0 && (n1 - k1) > 0) (k1 * (n2 - k2)) / ((n1 - k1) * k2) else NA_real_

  list(
    desenho = "indep", alt = alt, alpha = alpha,
    k1 = k1, n1 = n1, k2 = k2, n2 = n2,
    p1 = p1, p2 = p2, dif = dif, p_comb = p_comb,
    ep_h0 = ep_h0, ep_ic = ep_ic, z = z, qui2 = z^2,
    valor_p = valor_p_z, valor_p_z = valor_p_z,
    valor_p_fisher = valor_p_fisher, valor_p_fisher_bi = valor_p_fisher_bi,
    ic = ic, lim_unilateral = lim_unilateral,
    p1_aj = p1_aj, p2_aj = p2_aj, ep_aj = ep_aj, ic_aj = ic_aj,
    rr = rr, or_est = or_est,
    min_cel = min_cel, regra_ic_10 = regra_ic_10, regra_z_5 = regra_z_5,
    usa_fisher = usa_fisher, valor_p_decisao = valor_p_decisao,
    rejeita = valor_p_decisao <= alpha, rejeita_z = valor_p_z <= alpha
  )
}

calcular_duas_prop <- function(k1 = 38L, n1 = 80L, k2 = 26L, n2 = 80L, gama = 0.95) {
  calcular_duas_prop_indep(k1 = k1, n1 = n1, k2 = k2, n2 = n2, alt = "bilateral", alpha = 1 - gama)
}

calcular_duas_prop_mcnemar <- function(n11, n12, n21, n22, alt = c("bilateral", "maior", "menor"), alpha = 0.05) {
  alt <- match.arg(alt)
  n11 <- as.numeric(n11); n12 <- as.numeric(n12)
  n21 <- as.numeric(n21); n22 <- as.numeric(n22)
  n <- n11 + n12 + n21 + n22

  p1 <- (n11 + n12) / n
  p2 <- (n11 + n21) / n
  dif <- (n12 - n21) / n
  m_disc <- n12 + n21

  z <- if (m_disc > 0) (n12 - n21) / sqrt(m_disc) else 0
  qui2 <- z^2
  valor_p_z <- switch(
    alt,
    bilateral = 2 * stats::pnorm(-abs(z)),
    maior = stats::pnorm(z, lower.tail = FALSE),
    menor = stats::pnorm(z)
  )

  # Binomial exato sobre os pares discordantes sob H0: P(par discordante em (1,2)) = 0,5
  valor_p_binom <- if (m_disc == 0) {
    1
  } else {
    stats::binom.test(as.integer(round(n12)), as.integer(round(m_disc)), p = 0.5, alternative = alt_para_r(alt))$p.value
  }

  # Erro padrão e IC dependente (Agresti & Finlay seção 7.6, p. 203)
  ep_dep <- sqrt(max(0, m_disc - (n12 - n21)^2 / n)) / n
  ic_dep <- dif + c(-1, 1) * stats::qnorm(1 - alpha / 2) * ep_dep
  usa_binom <- m_disc <= 20
  valor_p_decisao <- if (usa_binom) valor_p_binom else valor_p_z

  list(
    desenho = "mcnemar", alt = alt, alpha = alpha,
    n11 = n11, n12 = n12, n21 = n21, n22 = n22, n = n,
    p1 = p1, p2 = p2, dif = dif, m_disc = m_disc,
    prop_disc_12 = if (m_disc > 0) n12 / m_disc else 0.5,
    z = z, qui2 = qui2, valor_p_z = valor_p_z, valor_p_binom = valor_p_binom,
    ep_dep = ep_dep, ic = ic_dep,
    usa_binom = usa_binom, valor_p_decisao = valor_p_decisao,
    rejeita = valor_p_decisao <= alpha
  )
}

# Aba 4: Permutação aleatória (exata ou Monte Carlo) e poder empírico sob não normalidade
presets_permutacao <- function() {
  list(
    cunningham_tcc = list(
      rotulo = tr(
        "Cunningham Cap. 3 (Tabela 3.8): TCC com enumeração exata das C(8, 4) = 70 atribuições",
        "Cunningham Ch. 3 (Table 3.8): CBT with exact enumeration of all C(8, 4) = 70 assignments"
      ),
      fonte = "tcc", cenario = "normal", estat = "media",
      delta = 3, n1 = 20L, n2 = 20L, sd1 = 5, sd2 = 5, b_perm = 1000L, alpha = 0.05,
      nota = tr(
        "Seção 3.7 (Tabelas 3.8–3.13): 4 tratados (10, 5, 16, 3; média 8,5) e 4 controles (5, 7, 8, 10; média 7,5). Como C(8, 4) = 70 é pequeno, o app enumera as 70 atribuições sob a nula aguda de Fisher (H₀: Yᵢ¹ = Yᵢ⁰ para todo i, eq. 3.32). A estatística |X̄₁ − X̄₂| = 1,00 é igualada ou superada em 60 das 70 (valor-p exato = 60/70 = 0,8571). O livro reporta p = 0,6, calculado com o arquivo ri.dta; a enumeração completa dá 0,8571, e nos dois casos a nula aguda não é rejeitada. As diferenças de medianas (7,5 − 7,5) e de postos médios (Tabela 3.13) valem zero (valor-p = 1,0000).",
        "Section 3.7 (Tables 3.8–3.13): 4 treated (10, 5, 16, 3; mean 8.5) and 4 control units (5, 7, 8, 10; mean 7.5). Since C(8, 4) = 70 is small, the app enumerates all 70 assignments under Fisher's sharp null (H₀: Yᵢ¹ = Yᵢ⁰ for every i, eq. 3.32). The statistic |X̄₁ − X̄₂| = 1.00 is met or exceeded in 60 of the 70 (exact p-value = 60/70 = 0.8571). The book reports p = 0.6, computed from the ri.dta file; full enumeration gives 0.8571, and in both cases the sharp null is not rejected. The median difference (7.5 − 7.5) and the mean-rank difference (Table 3.13) are both zero (p-value = 1.0000)."
      )
    ),
    af_7_7_perm = list(
      rotulo = tr(
        "Agresti & Finlay Ex. 7.7: anorexia real comparando permutação, t e Wilcoxon",
        "Agresti & Finlay Ex. 7.7: real anorexia data comparing permutation, t and Wilcoxon"
      ),
      fonte = "anorexia", cenario = "normal", estat = "media",
      delta = 3, n1 = 20L, n2 = 20L, sd1 = 5, sd2 = 5, b_perm = 1000L, alpha = 0.05,
      nota = tr(
        "Nos dados de anorexia (n₁ = 29, n₂ = 26), C(55, 29) ≈ 3,6 × 10¹⁵ impede enumeração completa; o valor-p por Monte Carlo usa (1 + #{|T*| ≥ |T_obs|})/(1 + B), permanecendo válido (Casella e Berger, Def. 8.3.26; Phipson e Smyth, 2010) e alinhado aos valores-p de Welch (0,1015) e Wilcoxon (0,1111).",
        "In the anorexia dataset (n₁ = 29, n₂ = 26), C(55, 29) ≈ 3.6 × 10¹⁵ precludes full enumeration; the Monte Carlo p-value uses (1 + #{|T*| ≥ |T_obs|})/(1 + B), remaining valid (Casella and Berger, Definition 8.3.26; Phipson and Smyth, 2010) and close to Welch's t (0.1015) and Wilcoxon (0.1111)."
      )
    ),
    sim_exp_shift = list(
      rotulo = tr(
        "Simulação: exponenciais deslocadas (assimetria forte, δ = 5, σ = 8, n = 20)",
        "Simulation: shifted exponentials (strong skewness, δ = 5, σ = 8, n = 20)"
      ),
      fonte = "sim", cenario = "exponencial", estat = "media",
      delta = 5, n1 = 20L, n2 = 20L, sd1 = 8, sd2 = 8, b_perm = 1000L, alpha = 0.05,
      nota = tr(
        "Duas populações de mesma forma exponencial (σ = 8) deslocadas por δ = 5: caudas longas à direita inflam a variância amostral e reduzem o poder do teste t e da permutação da média frente ao Wilcoxon e à permutação da mediana.",
        "Two populations sharing the same exponential shape (σ = 8) shifted by δ = 5: heavy right tails inflate sample variance and lower the power of the t test and mean permutation relative to Wilcoxon and median permutation."
      )
    ),
    sim_contaminada = list(
      rotulo = tr(
        "Simulação: cauda pesada com 10% de outliers (ponto de ruptura da média vs. postos)",
        "Simulation: heavy-tailed 10% outlier mixture (breakdown point of mean vs. ranks)"
      ),
      fonte = "sim", cenario = "contaminada", estat = "mediana",
      delta = 3.5, n1 = 20L, n2 = 20L, sd1 = 5, sd2 = 5, b_perm = 1000L, alpha = 0.05,
      nota = tr(
        "Mistura 90% N(0, σ²) + 10% com desvio 7× maior (reescalada para DP = 5; modelo de δ-contaminação com δ = 0,10, Casella e Berger, Ex. 10.2.1): poucos outliers severos inflam S² e derrubam o poder do teste t, ao passo que Wilcoxon e a permutação da mediana mantêm poder muito superior.",
        "90% N(0, σ²) + 10% mixture with 7× larger SD (rescaled to SD = 5; δ-contamination model with δ = 0.10, Casella and Berger, Example 10.2.1): a few severe outliers inflate S² and cut t-test power, whereas Wilcoxon and median permutation retain much higher power."
      )
    ),
    sim_normal = list(
      rotulo = tr(
        "Simulação: populações normais homocedásticas (ARE de Wilcoxon ≈ 95,5%)",
        "Simulation: homoscedastic normal populations (Wilcoxon ARE ≈ 95.5%)"
      ),
      fonte = "sim", cenario = "normal", estat = "media",
      delta = 3, n1 = 20L, n2 = 20L, sd1 = 5, sd2 = 5, b_perm = 1000L, alpha = 0.05,
      nota = tr(
        "Sob normalidade exata e variâncias iguais, o t combinado é o teste da razão de verossimilhanças (Casella e Berger, Exercício 8.41) e a referência de poder neste cenário; ainda assim, a permutação da média tem praticamente o mesmo poder e o Wilcoxon perde muito pouco (eficiência relativa assintótica 3/π ≈ 0,955; Lehmann, 1975).",
        "Under exact normality and equal variances, the pooled t is the likelihood ratio test (Casella and Berger, Exercise 8.41) and the power benchmark here; yet mean permutation nearly matches its power and Wilcoxon loses very little (asymptotic relative efficiency 3/π ≈ 0.955; Lehmann, 1975)."
      )
    ),
    sim_behrens_nula = list(
      rotulo = tr(
        "Simulação: heterocedasticidade desbalanceada sob H₀: δ = 0 (falha da permutabilidade)",
        "Simulation: unbalanced heteroscedasticity under H₀: δ = 0 (exchangeability failure)"
      ),
      fonte = "sim", cenario = "normal", estat = "media",
      delta = 0, n1 = 10L, n2 = 40L, sd1 = 12, sd2 = 3, b_perm = 1000L, alpha = 0.05,
      nota = tr(
        "Com μ₁ = μ₂ (δ = 0), mas σ₁ = 12 no grupo menor (n₁ = 10) e σ₂ = 3 no maior (n₂ = 40), vale a nula fraca de médias iguais, não a nula aguda: as observações não são permutáveis. O t combinado e a permutação de X̄₁ − X̄₂ rejeitam H₀: μ₁ = μ₂ em cerca de 29% dos estudos, e o Wilcoxon em cerca de 15%, todos muito acima de α = 5%; o t de Welch, um teste aproximado, fica perto de 5%.",
        "With μ₁ = μ₂ (δ = 0) but σ₁ = 12 in the smaller group (n₁ = 10) and σ₂ = 3 in the larger (n₂ = 40), the weak null of equal means holds but the sharp null does not: observations are not exchangeable. Pooled t and X̄₁ − X̄₂ permutation reject H₀: μ₁ = μ₂ in about 29% of studies and Wilcoxon in about 15%, all well above α = 5%; Welch's t, an approximate test, stays near 5%."
      )
    )
  )
}

estat_permutacao <- function(x, y, estat = c("media", "mediana", "postos")) {
  estat <- match.arg(estat)
  if (identical(estat, "media")) return(mean(x) - mean(y))
  if (identical(estat, "mediana")) return(stats::median(x) - stats::median(y))
  n1 <- length(x)
  n2 <- length(y)
  r <- rank(c(x, y), ties.method = "average")
  mean(r[seq_len(n1)]) - mean(r[(n1 + 1L):(n1 + n2)])
}

gerar_indices_perm <- function(n_tot, n1, b_perm = 1000L) {
  purrr::map(seq_len(as.integer(b_perm)), \(i) sample.int(n_tot, size = n1, replace = FALSE))
}

avaliar_permutacao <- function(x, y, estat = c("media", "mediana", "postos"), b_perm = 1000L,
                               exato_se_pequeno = TRUE, indices_perm = NULL) {
  estat <- match.arg(estat)
  n1 <- length(x)
  n2 <- length(y)
  n_tot <- n1 + n2
  combinado <- c(x, y)
  postos_comb <- rank(combinado, ties.method = "average")

  calc_particao <- function(idx1) {
    if (identical(estat, "media")) {
      s1 <- sum(combinado[idx1])
      return(s1 / n1 - (sum(combinado) - s1) / n2)
    }
    if (identical(estat, "mediana")) {
      return(stats::median(combinado[idx1]) - stats::median(combinado[-idx1]))
    }
    r1 <- sum(postos_comb[idx1])
    r1 / n1 - (sum(postos_comb) - r1) / n2
  }

  obs <- estat_permutacao(x, y, estat)
  n_comb <- choose(n_tot, n1)
  exato <- isTRUE(exato_se_pequeno) && n_comb <= 2000

  if (exato) {
    lista_idx <- utils::combn(n_tot, n1, simplify = FALSE)
    diffs_perm <- purrr::map_dbl(lista_idx, calc_particao)
    p_perm <- mean(abs(diffs_perm) >= abs(obs) - 1e-12)
  } else {
    if (is.null(indices_perm) || length(indices_perm) != b_perm) {
      indices_perm <- gerar_indices_perm(n_tot, n1, b_perm)
    }
    diffs_perm <- purrr::map_dbl(indices_perm, calc_particao)
    # Estimador Monte Carlo válido: inclui a partição observada no numerador e denominador
    p_perm <- (1 + sum(abs(diffs_perm) >= abs(obs) - 1e-12)) / (1 + length(diffs_perm))
  }

  t_we <- stats::t.test(x, y, var.equal = FALSE)
  t_eq <- stats::t.test(x, y, var.equal = TRUE)
  w_res <- suppressWarnings(stats::wilcox.test(x, y, exact = exato))

  list(
    x = x, y = y, estat = estat, exato = exato,
    n_particoes = if (exato) as.integer(round(n_comb)) else as.integer(length(diffs_perm)),
    diff_obs = obs, diffs_perm = diffs_perm,
    p_perm = p_perm, p_t = t_we$p.value, p_t_we = t_we$p.value,
    p_t_eq = t_eq$p.value, p_wilcox = w_res$p.value
  )
}

simular_permutacao_dados <- function(n1 = 20L, n2 = 20L, assimetrico = FALSE, n_perm = 500L) {
  forma <- if (assimetrico) "exponencial" else "normal"
  base_z <- gerar_base_indep(forma, n_max = max(n1, n2))
  am <- construir_amostras_indep(
    base_z, n1 = n1, n2 = n2,
    diff_mu = if (assimetrico) 5 else 3,
    sd1 = if (assimetrico) 8 else 5,
    sd2 = if (assimetrico) 8 else 5
  )
  avaliar_permutacao(am$x, am$y, estat = "media", b_perm = n_perm, exato_se_pequeno = FALSE)
}

# Mediana de cada linha sem apply(): ordena por linha e por valor numa única chamada a order()
medianas_linhas <- function(m) {
  k <- ncol(m)
  ord <- matrix(m[order(row(m), m)], nrow = nrow(m), byrow = TRUE)
  if (k %% 2L == 1L) ord[, (k + 1L) / 2L] else (ord[, k / 2L] + ord[, k / 2L + 1L]) / 2
}

gerar_base_poder_mc <- function(cenario = c("normal", "exponencial", "contaminada"), r_estudos = 400L, n_max = 60L) {
  cenario <- match.arg(cenario)
  tot <- as.integer(r_estudos) * as.integer(n_max)
  list(
    cenario = cenario,
    r_estudos = as.integer(r_estudos),
    n_max = as.integer(n_max),
    z1 = matrix(gerar_vetor_padronizado(tot, cenario), nrow = r_estudos, ncol = n_max),
    z2 = matrix(gerar_vetor_padronizado(tot, cenario), nrow = r_estudos, ncol = n_max)
  )
}

avaliar_poder_mc <- function(base_mc, n1 = 20L, n2 = 20L, delta = 3, sd1 = 5, sd2 = 5, alpha = 0.05, b_mc = 199L) {
  n1 <- min(max(4L, as.integer(n1)), base_mc$n_max)
  n2 <- min(max(4L, as.integer(n2)), base_mc$n_max)
  r_est <- base_mc$r_estudos
  n_tot <- n1 + n2

  mat1 <- 50 + delta + sd1 * base_mc$z1[, seq_len(n1), drop = FALSE]
  mat2 <- 50 + sd2 * base_mc$z2[, seq_len(n2), drop = FALSE]

  m1 <- rowMeans(mat1)
  m2 <- rowMeans(mat2)
  dif <- m1 - m2
  v1 <- rowSums((mat1 - m1)^2) / (n1 - 1L)
  v2 <- rowSums((mat2 - m2)^2) / (n2 - 1L)

  # t de Welch e t combinado
  a_w <- v1 / n1
  b_w <- v2 / n2
  ep_we <- sqrt(a_w + b_w)
  gl_we <- (a_w + b_w)^2 / (a_w^2 / (n1 - 1L) + b_w^2 / (n2 - 1L))
  p_we <- 2 * stats::pt(-abs(dif / ep_we), df = gl_we)

  gl_eq <- n1 + n2 - 2L
  s2_p <- ((n1 - 1L) * v1 + (n2 - 1L) * v2) / gl_eq
  ep_eq <- sqrt(s2_p * (1 / n1 + 1 / n2))
  p_eq <- 2 * stats::pt(-abs(dif / ep_eq), df = gl_eq)

  # Permutação de médias matricial: comb (r_est x n_tot) %*% pesos (n_tot x b_mc)
  comb <- cbind(mat1, mat2)
  pesos_lista <- purrr::map(seq_len(b_mc), \(b) {
    v <- rep(-1 / n2, n_tot)
    v[sample.int(n_tot, n1)] <- 1 / n1
    v
  })
  mat_pesos <- matrix(unlist(pesos_lista, use.names = FALSE), nrow = n_tot, ncol = b_mc)
  diffs_mc <- comb %*% mat_pesos
  p_perm_media <- (1 + rowSums(abs(diffs_mc) >= abs(dif) - 1e-12)) / (1 + b_mc)

  # Permutação da diferença de medianas, com os mesmos rótulos sorteados para os r_est estudos
  dif_med_obs <- medianas_linhas(mat1) - medianas_linhas(mat2)
  idx_lista <- purrr::map(seq_len(b_mc), \(b) which(mat_pesos[, b] > 0))
  diffs_med <- purrr::map(idx_lista, \(idx) medianas_linhas(comb[, idx, drop = FALSE]) - medianas_linhas(comb[, -idx, drop = FALSE]))
  diffs_med <- matrix(unlist(diffs_med, use.names = FALSE), nrow = r_est, ncol = b_mc)
  p_perm_mediana <- (1 + rowSums(abs(diffs_med) >= abs(dif_med_obs) - 1e-12)) / (1 + b_mc)

  # Wilcoxon soma de postos pela aproximação normal sem correção (no exato, equivale à permutação de postos médios)
  w1 <- purrr::map_dbl(seq_len(r_est), \(i) sum(rank(comb[i, ], ties.method = "average")[seq_len(n1)]))
  mu_w <- n1 * (n_tot + 1) / 2
  sd_w <- sqrt(n1 * n2 * (n_tot + 1) / 12)
  p_wilcox <- 2 * stats::pnorm(-abs(w1 - mu_w) / sd_w)

  list(
    r_estudos = r_est, sob_h0 = abs(delta) < 1e-12, alpha = alpha,
    taxa_perm_media = mean(p_perm_media <= alpha),
    taxa_perm_mediana = mean(p_perm_mediana <= alpha),
    taxa_welch = mean(p_we <= alpha),
    taxa_pooled = mean(p_eq <= alpha),
    taxa_wilcox = mean(p_wilcox <= alpha)
  )
}
