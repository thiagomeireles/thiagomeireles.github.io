# =============================================================================
# Script:  dados.R (cálculos puros de Estimação e intervalos de confiança)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-02
#
# Entrada:
#   - Parâmetros fornecidos pelos módulos de interface
# Saída:
#   - Funções puras para propriedades de estimadores, cobertura de ICs para a
#     média (t com S, Z com σ e Z aproximado com S + dados de Agresti & Finlay
#     Ex. 5.5), cobertura binomial exata (Wald, Wilson, Agresti-Coull e
#     Clopper-Pearson), MLE e inferência bayesiana Beta-Binomial (intervalo
#     central e região HPD)
# =============================================================================

limpar_zero <- function(x, tol = 1e-12) {
  ifelse(abs(x) < tol, 0, x)
}

fmt_ic <- function(inf, sup, digitos = 3) {
  sprintf(tr("[%s; %s]", "[%s, %s]"), fmt_num(limpar_zero(inf), digitos), fmt_num(limpar_zero(sup), digitos))
}

fmt_sinal <- function(x, digitos = 3) {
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

# Aba 1: Amostras padronizadas (média 0, variância 1) geradas no teto de n e k
# para que alterar n, σ ou o número de réplicas reaproveite os mesmos sorteios
gerar_base_propriedades <- function(pop = c("normal", "laplace", "exponencial"), n_max = 80L, k_max = 2000L) {
  pop <- match.arg(pop)
  tot <- as.integer(n_max) * as.integer(k_max)
  vals <- switch(
    pop,
    normal = stats::rnorm(tot),
    laplace = (stats::rexp(tot, rate = 1) - stats::rexp(tot, rate = 1)) / sqrt(2),
    exponencial = stats::rexp(tot, rate = 1) - 1
  )
  matrix(vals, nrow = k_max, ncol = n_max)
}

avaliar_propriedades <- function(mat_base, n = 20L, sigma = 5, k_rep = 1000L, pop = c("normal", "laplace", "exponencial"), mu = 50) {
  pop <- match.arg(pop)
  n <- min(max(2L, as.integer(n)), ncol(mat_base))
  k_rep <- min(max(50L, as.integer(k_rep)), nrow(mat_base))

  mat <- mu + sigma * mat_base[seq_len(k_rep), seq_len(n), drop = FALSE]
  medias <- rowMeans(mat)
  medianas <- purrr::map_dbl(seq_len(k_rep), \(i) stats::median(mat[i, ]))

  ss <- rowSums((mat - medias)^2)
  s2_n1 <- ss / (n - 1L)
  s2_n <- ss / n
  s2_otimo <- ss / (n + 1L)
  sigma2 <- sigma^2

  resumo <- function(est, alvo) {
    vies <- limpar_zero(mean(est) - alvo)
    vr <- limpar_zero(mean((est - mean(est))^2))
    c(media = mean(est), vies = vies, var = vr, ep = sqrt(vr), eqm = vr + vies^2)
  }

  # Mediana populacional: coincide com μ nas duas simétricas; fica abaixo de μ na exponencial
  mediana_pop <- if (identical(pop, "exponencial")) mu - (1 - log(2)) * sigma else mu

  # ARE teórica de Casella e Berger (Ex. 10.2.4) para mediana relativa à média nas simétricas
  are_teo <- switch(
    pop,
    normal = 2 / pi,
    laplace = 2,
    exponencial = NA_real_
  )

  # Fórmulas exatas sob normalidade (Casella e Berger, Exs. 7.3.3, 7.3.4 e 7.3.26)
  eqm_s2_teo <- if (identical(pop, "normal")) 2 * sigma2^2 / (n - 1L) else NA_real_
  eqm_s2n_teo <- if (identical(pop, "normal")) ((2 * n - 1L) / n^2) * sigma2^2 else NA_real_
  eqm_s2ot_teo <- if (identical(pop, "normal")) (2 / (n + 1L)) * sigma2^2 else NA_real_

  res_media <- resumo(medias, mu)
  res_mediana <- resumo(medianas, mu)
  res_s2_n1 <- resumo(s2_n1, sigma2)
  res_s2_n <- resumo(s2_n, sigma2)
  res_s2_ot <- resumo(s2_otimo, sigma2)

  list(
    pop = pop, n = n, k_rep = k_rep,
    mu = mu, mediana_pop = mediana_pop, sigma = sigma, sigma2 = sigma2,
    medias = medias, medianas = medianas,
    res_media = res_media,
    res_mediana = res_mediana,
    res_s2_n1 = res_s2_n1,
    res_s2_n = res_s2_n,
    res_s2_ot = res_s2_ot,
    razao_var_loc = unname(res_media["var"] / res_mediana["var"]),
    razao_eqm_var = unname(res_s2_n["eqm"] / res_s2_n1["eqm"]),
    are_teo = are_teo,
    vies_s2n_teo = -sigma2 / n,
    eqm_s2_teo = eqm_s2_teo,
    eqm_s2n_teo = eqm_s2n_teo,
    eqm_s2ot_teo = eqm_s2ot_teo
  )
}

# Aba 2: Mudança de peso (lb) de 29 meninas na terapia cognitivo-comportamental
# (Agresti e Finlay, Ex. 5.5, pp. 120–122; dados de Brian Everitt)
dados_anorexia_af <- function() {
  c(
    1.7, 0.7, -0.1, -0.7, -3.5, 14.9, 3.5, 17.1, -7.6, 1.6,
    11.7, 6.1, 1.4, -4.0, 20.9, -9.1, 2.1, 1.4, -0.3, -3.7,
    -1.4, -0.8, 2.4, 12.6, 1.9, 3.9, 0.1, 15.4, -0.7
  )
}

ic_anorexia_af <- function(gama = 0.95) {
  y <- dados_anorexia_af()
  n <- length(y)
  xbar <- mean(y)
  s <- stats::sd(y)
  ep <- s / sqrt(n)
  gl <- n - 1L
  t_crit <- stats::qt((1 + gama) / 2, df = gl)
  margem <- t_crit * ep
  list(
    n = n, gl = gl, xbar = xbar, mediana = stats::median(y),
    s = s, ep = ep, t_crit = t_crit, margem = margem,
    inf = xbar - margem, sup = xbar + margem
  )
}

sortear_amostras_media <- function(n_max = 60L, n_ics = 100L) {
  matrix(stats::rnorm(as.integer(n_max) * as.integer(n_ics)), nrow = n_ics, ncol = n_max)
}

calcular_ics_media <- function(mat_z, n = 15L, gama = 0.95, sigma = 5, metodo = c("t_s", "z_sigma", "z_s"), mu = 50) {
  metodo <- match.arg(metodo)
  n <- min(max(3L, as.integer(n)), ncol(mat_z))
  mat <- mu + sigma * mat_z[, seq_len(n), drop = FALSE]
  n_ics <- nrow(mat)

  xbar <- rowMeans(mat)
  s <- sqrt(rowSums((mat - xbar)^2) / (n - 1L))
  alfa_cauda <- (1 + gama) / 2

  crit <- if (identical(metodo, "t_s")) {
    stats::qt(alfa_cauda, df = n - 1L)
  } else {
    stats::qnorm(alfa_cauda)
  }

  ep <- if (identical(metodo, "z_sigma")) {
    rep(sigma / sqrt(n), n_ics)
  } else {
    s / sqrt(n)
  }

  inf <- xbar - crit * ep
  sup <- xbar + crit * ep
  cobre <- (inf <= mu) & (sup >= mu)

  # Cobertura exata teórica sob população normal: γ nos dois pivôs exatos,
  # e P(|T_{n-1}| ≤ z_{α/2}) quando se usa z com S estimado (Casella e Berger, Ex. 10.4.4)
  cob_teo <- if (identical(metodo, "z_s")) {
    2 * stats::pt(stats::qnorm(alfa_cauda), df = n - 1L) - 1
  } else {
    gama
  }

  list(
    df = data.frame(
      id = seq_len(n_ics), xbar = xbar, s = s, inf = inf, sup = sup, cobre = cobre,
      stringsAsFactors = FALSE
    ),
    n = n, gama = gama, sigma = sigma, mu = mu, metodo = metodo,
    crit = crit, cob_obs = mean(cobre), n_ok = sum(cobre),
    cob_teo = cob_teo, larg_media = mean(sup - inf)
  )
}

# Aba 3: Intervalos de confiança para proporção (fórmulas vetorizadas em y = 0..n)
ic_wald_vec <- function(y, n, z, truncar = FALSE) {
  phat <- y / n
  ep <- sqrt(phat * (1 - phat) / n)
  inf <- phat - z * ep
  sup <- phat + z * ep
  if (truncar) {
    inf <- pmax(0, inf)
    sup <- pmin(1, sup)
  }
  cbind(inf = inf, sup = sup)
}

ic_wilson_vec <- function(y, n, z) {
  phat <- y / n
  z2 <- z^2
  denom <- 1 + z2 / n
  centro <- (phat + z2 / (2 * n)) / denom
  margem <- (z * sqrt(phat * (1 - phat) / n + z2 / (4 * n^2))) / denom
  cbind(inf = pmax(0, centro - margem), sup = pmin(1, centro + margem))
}

ic_agresti_coull_vec <- function(y, n, z) {
  n_til <- n + 4
  p_til <- (y + 2) / n_til
  ep_til <- sqrt(p_til * (1 - p_til) / n_til)
  cbind(inf = pmax(0, p_til - z * ep_til), sup = pmin(1, p_til + z * ep_til))
}

ic_clopper_pearson_vec <- function(y, n, gama) {
  alfa2 <- (1 - gama) / 2
  y_int <- as.integer(round(y))
  inf <- ifelse(y_int <= 0L, 0, stats::qbeta(alfa2, pmax(y_int, 1L), n - y_int + 1L))
  sup <- ifelse(y_int >= n, 1, stats::qbeta(1 - alfa2, y_int + 1L, pmax(n - y_int, 1L)))
  cbind(inf = inf, sup = sup)
}

cobertura_exata_prop <- function(n = 25L, p_verd = 0.08, gama = 0.95) {
  n <- as.integer(n)
  ys <- seq.int(0L, n)
  probs <- stats::dbinom(ys, size = n, prob = p_verd)
  z <- stats::qnorm((1 + gama) / 2)

  w_wald <- ic_wald_vec(ys, n, z)
  w_wilson <- ic_wilson_vec(ys, n, z)
  w_ac <- ic_agresti_coull_vec(ys, n, z)
  w_cp <- ic_clopper_pearson_vec(ys, n, gama)

  avaliar <- function(mat) {
    cobre_y <- (mat[, "inf"] <= p_verd) & (p_verd <= mat[, "sup"])
    c(
      cobertura = sum(probs * cobre_y),
      largura = sum(probs * (mat[, "sup"] - mat[, "inf"]))
    )
  }

  list(
    n = n, p_verd = p_verd, gama = gama, z = z,
    np = n * p_verd, nq = n * (1 - p_verd),
    regra_15 = (n * p_verd >= 15) && (n * (1 - p_verd) >= 15),
    prob_borda = probs[1] + probs[n + 1L],
    wald = avaliar(w_wald),
    wilson = avaliar(w_wilson),
    agresti_coull = avaliar(w_ac),
    clopper_pearson = avaliar(w_cp)
  )
}

curva_cobertura_prop <- function(n = 25L, gama = 0.95, n_pontos = 240L) {
  n <- as.integer(n)
  ys <- seq.int(0L, n)
  z <- stats::qnorm((1 + gama) / 2)

  w_wald <- ic_wald_vec(ys, n, z)
  w_wilson <- ic_wilson_vec(ys, n, z)
  w_cp <- ic_clopper_pearson_vec(ys, n, gama)

  ps <- seq(0.005, 0.995, length.out = as.integer(n_pontos))
  cob_mat <- purrr::map(ps, \(pv) {
    pr <- stats::dbinom(ys, size = n, prob = pv)
    c(
      wald = sum(pr * ((w_wald[, "inf"] <= pv) & (pv <= w_wald[, "sup"]))),
      wilson = sum(pr * ((w_wilson[, "inf"] <= pv) & (pv <= w_wilson[, "sup"]))),
      cp = sum(pr * ((w_cp[, "inf"] <= pv) & (pv <= w_cp[, "sup"])))
    )
  })

  data.frame(
    p = ps,
    wald = purrr::map_dbl(cob_mat, "wald"),
    wilson = purrr::map_dbl(cob_mat, "wilson"),
    clopper_pearson = purrr::map_dbl(cob_mat, "cp"),
    stringsAsFactors = FALSE
  )
}

presets_amostra_prop <- function() {
  list(
    af_5_8 = list(
      rotulo = tr(
        "Agresti & Finlay Ex. 5.8: vegetarianos (y = 0 em n = 20, γ = 95%)",
        "Agresti & Finlay Ex. 5.8: vegetarians (y = 0 out of n = 20, γ = 95%)"
      ),
      y = 0L, n = 20L, gama = 0.95,
      nota = tr(
        "Ex. 5.8 (seção 5.4, p. 129) e Exercício 5.77: com 0 vegetarianos em 20 estudantes, Wald colapsa em [0,000; 0,000], Wilson dá [0,000; 0,161], Agresti-Coull dá [0,000; 0,194] (0,19 no livro com arredondamento intermediário) e Clopper-Pearson dá [0,000; 0,168].",
        "Ex. 5.8 (section 5.4, p. 129) and Exercise 5.77: with 0 vegetarians out of 20 students, Wald collapses to [0.000, 0.000], Wilson gives [0.000, 0.161], Agresti-Coull gives [0.000, 0.194] (0.19 in the book with intermediate rounding) and Clopper-Pearson gives [0.000, 0.168]."
      )
    ),
    af_5_1 = list(
      rotulo = tr(
        "Agresti & Finlay Ex. 5.1: Florida Poll (y = 396 em n = 1.200, γ = 95%)",
        "Agresti & Finlay Ex. 5.1: Florida Poll (y = 396 out of n = 1,200, γ = 95%)"
      ),
      y = 396L, n = 1200L, gama = 0.95,
      nota = tr(
        "Exs. 5.1 e 5.3 (seção 5.2, pp. 111–114): com 396 sim e 804 não (ambos ≥ 15), p̂ = 0,33 e ep = 0,0136; os quatro métodos coincidem em torno de [0,303; 0,357] (ou [0,295; 0,365] com γ = 99%), e o livro arredonda para (0,30; 0,36).",
        "Exs. 5.1 and 5.3 (section 5.2, pp. 111–114): with 396 yes and 804 no (both ≥ 15), p̂ = 0.33 and se = 0.0136; all four methods agree around [0.303, 0.357] (or [0.295, 0.365] at γ = 99%), which the book rounds to (0.30, 0.36)."
      )
    ),
    cb_10_4_7 = list(
      rotulo = tr(
        "Casella & Berger Ex. 10.4.7: amostra pequena (y = 1 em n = 12, γ = 90%)",
        "Casella & Berger Ex. 10.4.7: small sample (y = 1 out of n = 12, γ = 90%)"
      ),
      y = 1L, n = 12L, gama = 0.90,
      nota = tr(
        "Ex. 10.4.7 (seção 10.4.2, Figuras 10.4.1–10.4.2): com n = 12 e γ = 90%, Wald dá extremo inferior negativo e cobre bem menos que 90%. No livro, só o escore com correção de continuidade mantém cobertura ≥ 90% em todo p; o Wilson sem correção desta tabela oscila em torno de 90% e chega a cerca de 80% perto das bordas.",
        "Ex. 10.4.7 (section 10.4.2, Figures 10.4.1–10.4.2): with n = 12 and γ = 90%, Wald yields a negative lower bound and covers well below 90%. In the book, only the continuity-corrected score interval keeps coverage ≥ 90% for every p; the uncorrected Wilson interval in this table oscillates around 90% and dips to about 80% near the boundaries."
      )
    ),
    livre = list(
      rotulo = tr("Valores livres", "Custom values"),
      y = 2L, n = 25L, gama = 0.95,
      nota = NULL
    )
  )
}

intervalos_amostra_prop <- function(y = 0L, n = 20L, gama = 0.95) {
  n <- max(1L, as.integer(n))
  y <- min(max(0L, as.integer(y)), n)
  z <- stats::qnorm((1 + gama) / 2)
  phat <- y / n

  w_bruto <- as.numeric(ic_wald_vec(y, n, z, truncar = FALSE))
  w_wilson <- as.numeric(ic_wilson_vec(y, n, z))
  w_ac <- as.numeric(ic_agresti_coull_vec(y, n, z))
  w_cp <- as.numeric(ic_clopper_pearson_vec(y, n, gama))
  w_cons <- phat + c(-1, 1) * z * sqrt(1 / (4 * n))

  list(
    y = y, n = n, gama = gama, z = z, phat = phat,
    regra_15 = (y >= 15L) && (n - y >= 15L),
    wald = w_bruto,
    # Sem truncar, como o Wald: o cartão Cuidados avisa que ele pode sair de [0, 1]
    wald_cons = w_cons,
    wilson = w_wilson,
    agresti_coull = w_ac,
    clopper_pearson = w_cp
  )
}

# Aba 4: Região HPD exata para Beta(a, b) (Casella e Berger, Corolário 9.3.10)
hpd_beta <- function(a, b, gama = 0.95) {
  if (abs(a - 1) < 1e-12 && abs(b - 1) < 1e-12) {
    return(c((1 - gama) / 2, (1 + gama) / 2))
  }
  if (a <= 1 && b > 1) {
    return(c(0, stats::qbeta(gama, a, b)))
  }
  if (a > 1 && b <= 1) {
    return(c(stats::qbeta(1 - gama, a, b), 1))
  }
  if (a > 1 && b > 1) {
    alfa <- 1 - gama
    larg <- function(u) stats::qbeta(u + gama, a, b) - stats::qbeta(u, a, b)
    ot <- stats::optimize(larg, c(0, alfa), tol = 1e-10)$minimum
    return(c(stats::qbeta(ot, a, b), stats::qbeta(ot + gama, a, b)))
  }
  stats::qbeta(c((1 - gama) / 2, (1 + gama) / 2), a, b)
}

presets_mle_bayes <- function() {
  list(
    padrao = list(
      rotulo = tr(
        "Amostra moderada com priori uniforme (n = 20, y = 6, Beta(1, 1))",
        "Moderate sample with uniform prior (n = 20, y = 6, Beta(1, 1))"
      ),
      n = 20L, y = 6L, alpha0 = 1, beta0 = 1, gama = 0.95,
      nota = tr(
        "Com Beta(1, 1) (Bayes, 1763; Laplace; Gelman et al., seção 2.1, eq. 2.3), a moda a posteriori coincide com a MLE y/n = 0,300, enquanto a média a posteriori (y + 1)/(n + 2) = 7/22 = 0,318 puxa levemente a estimativa para 0,50.",
        "Under Beta(1, 1) (Bayes, 1763; Laplace; Gelman et al., section 2.1, eq. 2.3), the posterior mode equals the MLE y/n = 0.300, whereas the posterior mean (y + 1)/(n + 2) = 7/22 = 0.318 pulls the estimate slightly toward 0.50."
      )
    ),
    cb_zero = list(
      rotulo = tr(
        "Casella & Berger Tabela 7.3.1: borda y = 0 em n = 10, Beta(1, 1)",
        "Casella & Berger Table 7.3.1: boundary y = 0 out of n = 10, Beta(1, 1)"
      ),
      n = 10L, y = 0L, alpha0 = 1, beta0 = 1, gama = 0.95,
      nota = tr(
        "Tabela 7.3.1 (seção 7.3.4, Ex. 7.3.30): em y = 0, a MLE é 0,0000 e Wald colapsa em [0; 0]. Já a regra de Bayes vale 0,0611 sob perda absoluta (mediana) e 1/12 = 0,0833 sob perda quadrática (lei de sucessão de Laplace, Gelman et al., eq. 2.6), com HPD 95% [0,000; 0,238] mais curto que o intervalo central [0,002; 0,285].",
        "Table 7.3.1 (section 7.3.4, Ex. 7.3.30): at y = 0, the MLE is 0.0000 and Wald collapses to [0, 0]. The Bayes rule is 0.0611 under absolute loss (median) and 1/12 = 0.0833 under squared-error loss (Laplace's law of succession, Gelman et al., eq. 2.6), with 95% HPD [0.000, 0.238] shorter than the central interval [0.002, 0.285]."
      )
    ),
    placenta_unif = list(
      rotulo = tr(
        "Gelman et al. Tabela 2.1: placenta previa, Beta(1, 1) (n = 980, y = 437)",
        "Gelman et al. Table 2.1: placenta previa, Beta(1, 1) (n = 980, y = 437)"
      ),
      n = 980L, y = 437L, alpha0 = 1, beta0 = 1, gama = 0.95,
      nota = tr(
        "Seção 2.4 (pp. 37–38, Tabela 2.1): 437 meninas em 980 nascimentos com placenta previa na Alemanha (y/n = 0,446, contra 0,485 na população geral). Com n = 980, a posteriori Beta(438, 544) tem média e mediana 0,446 e intervalo central 95% [0,415; 0,477], praticamente idêntico ao intervalo frequentista.",
        "Section 2.4 (pp. 37–38, Table 2.1): 437 girls in 980 placenta previa births in Germany (y/n = 0.446, versus 0.485 in the general population). With n = 980, the Beta(438, 544) posterior has mean and median 0.446 and 95% central interval [0.415, 0.477], virtually identical to the frequentist interval."
      )
    ),
    placenta_inf = list(
      rotulo = tr(
        "Gelman et al. Tabela 2.1: placenta previa, priori informativa (α₀ = 97, β₀ = 103)",
        "Gelman et al. Table 2.1: placenta previa, informative prior (α₀ = 97, β₀ = 103)"
      ),
      n = 980L, y = 437L, alpha0 = 97, beta0 = 103, gama = 0.95,
      nota = tr(
        "Última linha da Tabela 2.1 (p. 38): priori centrada em 0,485 com α₀ + β₀ = 200 (equivalente a 198 nascimentos prévios). Os dados recebem peso n/(α₀ + β₀ + n) = 83,1%, levando a mediana a 0,453 e o intervalo 95% a [0,424; 0,481], que ainda exclui 0,485.",
        "Bottom row of Table 2.1 (p. 38): prior centered at 0.485 with α₀ + β₀ = 200 (equivalent to 198 prior births). The data carry weight n/(α₀ + β₀ + n) = 83.1%, shifting the median to 0.453 and the 95% interval to [0.424, 0.481], which still excludes 0.485."
      )
    ),
    jeffreys = list(
      rotulo = tr(
        "Gelman et al. Seção 2.8: priori de Jeffreys Beta(0,5; 0,5) (n = 20, y = 6)",
        "Gelman et al. Section 2.8: Jeffreys prior Beta(0.5, 0.5) (n = 20, y = 6)"
      ),
      n = 20L, y = 6L, alpha0 = 0.5, beta0 = 0.5, gama = 0.95,
      nota = tr(
        "Seção 2.8 (eq. 2.20, pp. 52–53): p(θ) ∝ [J(θ)]^(1/2) resulta em Beta(1/2, 1/2), invariante por reparametrizações biunívocas φ = h(θ) e com mais massa perto de 0 e de 1 que a uniforme Beta(1, 1).",
        "Section 2.8 (eq. 2.20, pp. 52–53): p(θ) ∝ [J(θ)]^(1/2) yields Beta(1/2, 1/2), invariant under one-to-one reparameterizations φ = h(θ) and with more mass near 0 and 1 than the uniform Beta(1, 1)."
      )
    ),
    livre = list(
      rotulo = tr("Valores livres", "Custom values"),
      n = 20L, y = 6L, alpha0 = 1, beta0 = 1, gama = 0.95,
      nota = NULL
    )
  )
}

comparar_mle_bayes <- function(n = 20L, y = 6L, alpha0 = 1, beta0 = 1, gama = 0.95) {
  n <- max(1L, as.integer(n))
  y <- min(max(0L, as.integer(y)), n)
  a_post <- alpha0 + y
  b_post <- beta0 + n - y

  # Grade adaptativa fina: cobre [0, 1] e adensa ao redor da posteriori e da MLE
  media_post <- a_post / (a_post + b_post)
  dp_post <- sqrt((a_post * b_post) / ((a_post + b_post)^2 * (a_post + b_post + 1)))
  mle <- y / n

  viz_post <- seq(max(1e-4, media_post - 5 * dp_post), min(1 - 1e-4, media_post + 5 * dp_post), length.out = 500L)
  p_grid <- sort(unique(c(seq(0.001, 0.999, length.out = 600L), viz_post)))

  log_lik <- stats::dbinom(y, size = n, prob = p_grid, log = TRUE)
  log_lik_max <- stats::dbinom(y, size = n, prob = mle, log = TRUE)
  lik_norm <- exp(log_lik - log_lik_max)

  priori <- stats::dbeta(p_grid, alpha0, beta0)
  post <- stats::dbeta(p_grid, a_post, b_post)

  # Evita que assíntotas nas bordas (ex.: Beta(0,5; 0,5)) achatem a escala vertical
  teto_post <- max(post[is.finite(post) & p_grid >= 0.005 & p_grid <= 0.995])
  if (!is.finite(teto_post) || teto_post <= 0) teto_post <- 1
  priori_plot <- pmin(priori, 1.35 * teto_post)
  post_plot <- pmin(post, 1.35 * teto_post)

  z <- stats::qnorm((1 + gama) / 2)
  ic_w <- as.numeric(ic_wald_vec(y, n, z, truncar = FALSE))
  ic_wil <- as.numeric(ic_wilson_vec(y, n, z))
  ic_cent <- stats::qbeta(c((1 - gama) / 2, (1 + gama) / 2), a_post, b_post)
  ic_hpd <- hpd_beta(a_post, b_post, gama)

  mediana_post <- stats::qbeta(0.5, a_post, b_post)
  moda_post <- if (a_post > 1 && b_post > 1) {
    (a_post - 1) / (a_post + b_post - 2)
  } else if (a_post <= 1 && b_post > 1) {
    0
  } else if (a_post > 1 && b_post <= 1) {
    1
  } else {
    NA_real_
  }

  media_priori <- alpha0 / (alpha0 + beta0)
  peso_dados <- n / (alpha0 + beta0 + n)

  # Janela horizontal útil quando n é grande (ex.: placenta previa, n = 980)
  lim_x <- if (dp_post < 0.04) {
    c(
      max(0, min(ic_cent[1], ic_wil[1], mle) - 3 * dp_post),
      min(1, max(ic_cent[2], ic_wil[2], media_priori) + 3 * dp_post)
    )
  } else {
    c(0, 1)
  }

  list(
    df = data.frame(
      p = p_grid, lik_norm = lik_norm, priori = priori_plot, post = post_plot,
      escala_lik = teto_post, stringsAsFactors = FALSE
    ),
    n = n, y = y, alpha0 = alpha0, beta0 = beta0, gama = gama,
    a_post = a_post, b_post = b_post,
    mle = mle, media_priori = media_priori, peso_dados = peso_dados,
    media_post = media_post, mediana_post = mediana_post, moda_post = moda_post,
    dp_post = dp_post,
    ic_wald = ic_w, ic_wilson = ic_wil,
    ic_central = ic_cent, ic_hpd = ic_hpd,
    lim_x = lim_x
  )
}
