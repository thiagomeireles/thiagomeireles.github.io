# =============================================================================
# Script:  dados.R (cálculos puros de Testes de hipóteses)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-03
#
# Entrada:
#   - Parâmetros fornecidos pelos módulos de interface
# Saída:
#   - Funções puras para testes Z, t, proporção (aproximação normal + binomial
#     exato + ICs de Wilson e Wald) e qui-quadrado para variância; erros tipo I
#     e tipo II e poder para média e proporção; função poder exata (Z e t não
#     central), comparação UMP vs. bilateral (Casella & Berger, Fig. 8.3.3) e
#     planejamento de n; simulação reutilizável de múltiplos testes (sem
#     correção, Bonferroni e Benjamini-Hochberg) e árvore de falsas descobertas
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

# Intervalo de escore de Wilson (inversão algébrica exata do teste Z da proporção)
ic_wilson_prop <- function(y, n, alpha = 0.05) {
  phat <- y / n
  z <- stats::qnorm(1 - alpha / 2)
  z2 <- z^2
  denom <- 1 + z2 / n
  centro <- (phat + z2 / (2 * n)) / denom
  margem <- (z * sqrt(phat * (1 - phat) / n + z2 / (4 * n^2))) / denom
  c(max(0, centro - margem), min(1, centro + margem))
}

ic_wald_prop <- function(y, n, alpha = 0.05) {
  phat <- y / n
  z <- stats::qnorm(1 - alpha / 2)
  ep <- sqrt(phat * (1 - phat) / n)
  phat + c(-1, 1) * z * ep
}

# Aba 1: Exemplos reais dos livros-texto
presets_passos_teste <- function() {
  list(
    mb_12_2 = list(
      rotulo = tr(
        "Morettin & Bussab Ex. 12.2: pacotes de café (Z bilateral, n = 16, α = 1%)",
        "Morettin & Bussab Ex. 12.2: coffee packs (two-sided Z, n = 16, α = 1%)"
      ),
      tipo = "media_z", alt = "bilateral", alpha = 0.01,
      xbar = 492, mu0 = 500, disp = 20, n_media = 16L,
      y_prop = 104L, n_prop = 200L, p0 = 0.60,
      s2_obs = 169, sigma2_0 = 100, n_var = 16L,
      nota = tr(
        "Ex. 12.2 (seção 12.5, pp. 339–340): X ~ N(μ, 400), H₀: μ = 500 g vs. H₁: μ ≠ 500 g, ep = 5, x̄₀ = 492 e α = 1%. Com z₀ = −1,60 e valor-p = 0,1096 > 0,01, não se rejeita H₀ (cortes exatos 487,12 e 512,88; o livro usa z = 2,58 da tabela e obtém 487,1 e 512,9).",
        "Ex. 12.2 (section 12.5, pp. 339–340): X ~ N(μ, 400), H₀: μ = 500 g vs. H₁: μ ≠ 500 g, se = 5, x̄₀ = 492 and α = 1%. With z₀ = −1.60 and p-value = 0.1096 > 0.01, H₀ is not rejected (exact cutoffs 487.12 and 512.88; the book uses tabular z = 2.58 to get 487.1 and 512.9)."
      )
    ),
    mb_12_10 = list(
      rotulo = tr(
        "Morettin & Bussab Ex. 12.10: nicotina em cigarros (t unilateral >, n = 25)",
        "Morettin & Bussab Ex. 12.10: cigarette nicotine (one-sided t >, n = 25)"
      ),
      tipo = "media_t", alt = "maior", alpha = 0.05,
      xbar = 31.5, mu0 = 30, disp = 3, n_media = 25L,
      y_prop = 104L, n_prop = 200L, p0 = 0.60,
      s2_obs = 169, sigma2_0 = 100, n_var = 16L,
      nota = tr(
        "Ex. 12.10 (seção 12.10, pp. 356–357): H₀: μ = 30 mg vs. H₁: μ > 30 mg, n = 25 (gl = 24), x̄₀ = 31,5 e s₀ = 3. Resulta em t₀ = 2,50 > t_c = 1,711 e valor-p = 0,0098 (0,01 no livro), rejeitando H₀; o IC 95% bilateral [30,26; 32,74] também exclui 30.",
        "Ex. 12.10 (section 12.10, pp. 356–357): H₀: μ = 30 mg vs. H₁: μ > 30 mg, n = 25 (df = 24), x̄₀ = 31.5 and s₀ = 3. Yields t₀ = 2.50 > t_c = 1.711 and p-value = 0.0098 (0.01 in the book), rejecting H₀; the 95% two-sided CI [30.26, 32.74] also excludes 30."
      )
    ),
    af_6_4 = list(
      rotulo = tr(
        "Agresti & Finlay Ex. 6.4: terapia na anorexia (t unilateral >, n = 29)",
        "Agresti & Finlay Ex. 6.4: anorexia therapy (one-sided t >, n = 29)"
      ),
      tipo = "media_t", alt = "maior", alpha = 0.05,
      xbar = 3.007, mu0 = 0, disp = 7.309, n_media = 29L,
      y_prop = 104L, n_prop = 200L, p0 = 0.60,
      s2_obs = 169, sigma2_0 = 100, n_var = 16L,
      nota = tr(
        "Ex. 6.4 (seção 6.2, pp. 151–153; resumo do SPSS sobre os pesos não arredondados): H₀: μ = 0 vs. H₁: μ > 0, n = 29 (gl = 28), ȳ = 3,007 lb, s = 7,309. Dá t = 2,22 e valor-p unilateral 0,0175 (0,017 no livro; bilateral 0,0350), de modo que o teste rejeita H₀ a 5%, mas não a 1%. O livro também mostra o IC 95% bilateral [0,227; 5,787].",
        "Ex. 6.4 (section 6.2, pp. 151–153; SPSS summary on unrounded weights): H₀: μ = 0 vs. H₁: μ > 0, n = 29 (df = 28), ȳ = 3.007 lb, s = 7.309. Gives t = 2.22 and one-sided p-value 0.0175 (0.017 in the book; two-sided 0.0350), so the test rejects H₀ at 5% but not at 1%. The book also reports the two-sided 95% CI [0.227, 5.787]."
      )
    ),
    af_6_2 = list(
      rotulo = tr(
        "Agresti & Finlay Ex. 6.2: ideologia GSS, subamostra (t bilateral, n = 186)",
        "Agresti & Finlay Ex. 6.2: GSS ideology, subsample (two-sided t, n = 186)"
      ),
      tipo = "media_t", alt = "bilateral", alpha = 0.05,
      xbar = 4.075, mu0 = 4.0, disp = 1.512, n_media = 186L,
      y_prop = 104L, n_prop = 200L, p0 = 0.60,
      s2_obs = 169, sigma2_0 = 100, n_var = 16L,
      nota = tr(
        "Exs. 6.2 e 6.3 (seção 6.2, pp. 149–151, escala de 1 a 7 com 4 = moderado): n = 186, ȳ = 4,075 e s = 1,512 geram ep = 0,111, t = 0,68, valor-p = 0,4996 (0,50 no livro) e IC 95% [3,856; 4,294], compatível com μ = 4,0.",
        "Exs. 6.2 and 6.3 (section 6.2, pp. 149–151, 1-to-7 scale with 4 = moderate): n = 186, ȳ = 4.075 and s = 1.512 give se = 0.111, t = 0.68, p-value = 0.4996 (0.50 in the book) and 95% CI [3.856, 4.294], consistent with μ = 4.0."
      )
    ),
    af_6_7 = list(
      rotulo = tr(
        "Agresti & Finlay Ex. 6.7: ideologia GSS, amostra toda (n = 1.331, efeito minúsculo)",
        "Agresti & Finlay Ex. 6.7: GSS ideology, full sample (n = 1,331, tiny effect)"
      ),
      tipo = "media_t", alt = "bilateral", alpha = 0.05,
      xbar = 4.12, mu0 = 4.0, disp = 1.38, n_media = 1331L,
      y_prop = 104L, n_prop = 200L, p0 = 0.60,
      s2_obs = 169, sigma2_0 = 100, n_var = 16L,
      nota = tr(
        "Ex. 6.7 (seção 6.5, pp. 163–164, resumos impressos): na amostra total (n = 1.331), ȳ = 4,12 e s = 1,38 reduzem o erro padrão a 0,0378, elevando t a 3,17 (valor-p = 0,0015; 0,001 no livro). O desvio de 0,12 ponto numa escala de 1 a 7 é estatisticamente significante, mas praticamente pequeno (IC 95% [4,046; 4,194]).",
        "Ex. 6.7 (section 6.5, pp. 163–164, printed summaries): in the full sample (n = 1,331), ȳ = 4.12 and s = 1.38 shrink the standard error to 0.0378, raising t to 3.17 (p-value = 0.0015; 0.001 in the book). A 0.12-point shift on a 1-to-7 scale is statistically significant yet practically small (95% CI [4.046, 4.194])."
      )
    ),
    mb_12_3 = list(
      rotulo = tr(
        "Morettin & Bussab Exs. 12.3 e 12.5: audiência de TV (proporção <, y = 104 em 200)",
        "Morettin & Bussab Exs. 12.3 & 12.5: TV ratings (proportion <, y = 104 out of 200)"
      ),
      tipo = "prop", alt = "menor", alpha = 0.05,
      xbar = 492, mu0 = 500, disp = 20, n_media = 16L,
      y_prop = 104L, n_prop = 200L, p0 = 0.60,
      s2_obs = 169, sigma2_0 = 100, n_var = 16L,
      nota = tr(
        "Exs. 12.3 e 12.5 (seções 12.6 e 12.8, pp. 342–343 e 348–349): H₀: p = 0,60 vs. H₁: p < 0,60, p̂ = 104/200 = 0,52 e ep₀ = √(0,24/200) = 0,0346. O corte é p̂_c = 0,543 (0,544 no livro), z₀ = −2,31 (−2,30 no livro) e valor-p normal = 0,0105 (0,01 no livro; binomial exato 0,0131), rejeitando H₀.",
        "Exs. 12.3 and 12.5 (sections 12.6 and 12.8, pp. 342–343 and 348–349): H₀: p = 0.60 vs. H₁: p < 0.60, p̂ = 104/200 = 0.52 and se₀ = √(0.24/200) = 0.0346. The cutoff is p̂_c = 0.543 (0.544 in the book), z₀ = −2.31 (−2.30 in the book) and normal p-value = 0.0105 (0.01 in the book; exact binomial 0.0131), rejecting H₀."
      )
    ),
    af_6_6 = list(
      rotulo = tr(
        "Agresti & Finlay Ex. 6.6: Florida Poll (proporção bilateral, y = 624 em 1.200)",
        "Agresti & Finlay Ex. 6.6: Florida Poll (two-sided proportion, y = 624 out of 1,200)"
      ),
      tipo = "prop", alt = "bilateral", alpha = 0.05,
      xbar = 492, mu0 = 500, disp = 20, n_media = 16L,
      y_prop = 624L, n_prop = 1200L, p0 = 0.50,
      s2_obs = 169, sigma2_0 = 100, n_var = 16L,
      nota = tr(
        "Ex. 6.6 (seção 6.3, pp. 157–159): H₀: π = 0,50 vs. H₁: π ≠ 0,50 com π̂ = 0,52 (624/1.200) dá ep₀ = 0,0144, z = 1,39 e valor-p = 0,1659 (0,16 pela Tabela A do livro), sem rejeitar H₀. Se a mesma taxa 0,52 viesse de n = 4.800 (y = 2.496), z dobraria para 2,77 e o valor-p cairia a 0,0056.",
        "Ex. 6.6 (section 6.3, pp. 157–159): H₀: π = 0.50 vs. H₁: π ≠ 0.50 with π̂ = 0.52 (624/1,200) gives se₀ = 0.0144, z = 1.39 and p-value = 0.1659 (0.16 from Table A in the book), not rejecting H₀. With the same 0.52 share at n = 4,800 (y = 2,496), z doubles to 2.77 and the p-value drops to 0.0056."
      )
    ),
    af_6_10 = list(
      rotulo = tr(
        "Agresti & Finlay Ex. 6.10: seleção gerencial (n = 10 pequeno, y = 1, binomial)",
        "Agresti & Finlay Ex. 6.10: managerial trainees (small n = 10, y = 1, binomial)"
      ),
      tipo = "prop", alt = "menor", alpha = 0.05,
      xbar = 492, mu0 = 500, disp = 20, n_media = 16L,
      y_prop = 1L, n_prop = 10L, p0 = 0.50,
      s2_obs = 169, sigma2_0 = 100, n_var = 16L,
      nota = tr(
        "Exs. 6.1 e 6.10 (abertura do capítulo e seção 6.7, pp. 143–144 e 170–173): com y = 1 mulher em n = 10 e H₀: π = 0,50, a contagem esperada np₀ = 5 viola a regra ≥ 10 para o teste Z. O teste binomial exato soma P(0) + P(1) = 11/1.024 = 0,0107 (0,011 na Tabela 6.6 arredondada; bilateral 0,0215 vs. 0,022 no livro), enquanto a aproximação normal dá só 0,0057, quase a metade.",
        "Exs. 6.1 and 6.10 (chapter opening and section 6.7, pp. 143–144 and 170–173): with y = 1 woman out of n = 10 and H₀: π = 0.50, expected count np₀ = 5 violates the ≥ 10 rule for the Z test. The exact binomial test sums P(0) + P(1) = 11/1,024 = 0.0107 (0.011 from rounded Table 6.6; two-sided 0.0215 vs. 0.022 in the book), whereas the normal approximation gives only 0.0057, about half."
      )
    ),
    mb_12_8 = list(
      rotulo = tr(
        "Morettin & Bussab Ex. 12.8: variância do café (qui-quadrado bilateral, n = 16)",
        "Morettin & Bussab Ex. 12.8: coffee variance (two-sided chi-squared, n = 16)"
      ),
      tipo = "var_qui2", alt = "bilateral", alpha = 0.05,
      xbar = 492, mu0 = 500, disp = 20, n_media = 16L,
      y_prop = 104L, n_prop = 200L, p0 = 0.60,
      s2_obs = 169, sigma2_0 = 100, n_var = 16L,
      nota = tr(
        "Ex. 12.8 (seção 12.9, p. 353): H₀: σ² = 100 g² vs. H₁: σ² ≠ 100 g² com n = 16 (gl = 15), s₀² = 169 e α = 5%. A região crítica assimétrica é (0; 6,262] ∪ [27,488; +∞); como χ₀² = 15 × 169 / 100 = 25,35 fica fora da RC (valor-p bicaudal 2 min = 0,0909) e 100 pertence ao IC 95% [92,22; 404,81], não se rejeita H₀.",
        "Ex. 12.8 (section 12.9, p. 353): H₀: σ² = 100 g² vs. H₁: σ² ≠ 100 g² with n = 16 (df = 15), s₀² = 169 and α = 5%. The asymmetric critical region is (0, 6.262] ∪ [27.488, +∞); since χ₀² = 15 × 169 / 100 = 25.35 lies outside the CR (equal-tail p-value 2 min = 0.0909) and 100 lies inside the 95% CI [92.22, 404.81], H₀ is not rejected."
      )
    ),
    livre = list(
      rotulo = tr("Valores livres", "Custom values"),
      tipo = "media_t", alt = "bilateral", alpha = 0.05,
      xbar = 52.2, mu0 = 50, disp = 6, n_media = 30L,
      y_prop = 62L, n_prop = 100L, p0 = 0.50,
      s2_obs = 140, sigma2_0 = 100, n_var = 20L,
      nota = NULL
    )
  )
}

calcular_teste_hipotese <- function(
  tipo = c("media_z", "media_t", "prop", "var_qui2"),
  est_obs,
  h0_val,
  disp = NA_real_,
  n,
  alt = c("bilateral", "maior", "menor"),
  alpha = 0.05,
  y_prop = NULL
) {
  tipo <- match.arg(tipo)
  alt <- match.arg(alt)
  n <- as.integer(round(n))

  if (identical(tipo, "prop")) {
    y_int <- if (!is.null(y_prop)) as.integer(round(y_prop)) else as.integer(round(est_obs * n))
    y_int <- min(max(0L, y_int), n)
    phat <- y_int / n
    ep <- sqrt(h0_val * (1 - h0_val) / n)
    stat <- (phat - h0_val) / ep
    gl <- NA_integer_

    p_esq <- stats::pnorm(stat)
    p_dir <- stats::pnorm(stat, lower.tail = FALSE)
    valor_p <- switch(alt, bilateral = 2 * min(p_esq, p_dir), maior = p_dir, menor = p_esq)

    crit <- switch(
      alt,
      bilateral = c(stats::qnorm(alpha / 2), stats::qnorm(1 - alpha / 2)),
      maior = c(NA_real_, stats::qnorm(1 - alpha)),
      menor = c(stats::qnorm(alpha), NA_real_)
    )
    crit_orig <- h0_val + crit * ep

    # Teste binomial exato (Agresti & Finlay, seção 6.7: 2 × menor cauda vs. stats::binom.test)
    pb_esq <- stats::pbinom(y_int, size = n, prob = h0_val)
    pb_dir <- stats::pbinom(y_int - 1L, size = n, prob = h0_val, lower.tail = FALSE)
    valor_p_binom <- switch(
      alt,
      bilateral = min(1, 2 * min(pb_esq, pb_dir)),
      maior = pb_dir,
      menor = pb_esq
    )
    alt_r <- switch(alt, bilateral = "two.sided", maior = "greater", menor = "less")
    valor_p_binom_r <- stats::binom.test(y_int, n, p = h0_val, alternative = alt_r)$p.value

    ic_bi <- ic_wilson_prop(y_int, n, alpha)
    ic_wald <- ic_wald_prop(y_int, n, alpha)
    # Dual do teste unilateral: limite de Wilson com z_(1 − α) numa só ponta
    wilson_uni <- ic_wilson_prop(y_int, n, 2 * alpha)
    lim_uni <- switch(alt, bilateral = NULL, maior = c(wilson_uni[1], 1), menor = c(0, wilson_uni[2]))

    # Com np₀ < 10 ou n(1 − p₀) < 10, a decisão segue o binomial exato (Agresti & Finlay, seção 6.7)
    regra_10 <- (n * h0_val >= 10) && (n * (1 - h0_val) >= 10)
    valor_p_decisao <- if (regra_10) valor_p else valor_p_binom

    return(list(
      tipo = tipo, alt = alt, alpha = alpha, n = n, gl = gl,
      est_obs = phat, y = y_int, h0_val = h0_val, ep = ep, stat = stat,
      valor_p = valor_p, valor_p_binom = valor_p_binom, valor_p_binom_r = valor_p_binom_r,
      regra_10 = regra_10, usa_binom = !regra_10,
      np0 = n * h0_val, nq0 = n * (1 - h0_val),
      crit = crit, crit_orig = crit_orig,
      ic_bilateral = ic_bi, ic_wald = ic_wald, limite_unilateral = lim_uni,
      valor_p_decisao = valor_p_decisao,
      rejeita_normal = valor_p <= alpha,
      rejeita = valor_p_decisao <= alpha
    ))
  }

  if (identical(tipo, "var_qui2")) {
    gl <- n - 1L
    stat <- gl * est_obs / h0_val
    p_esq <- stats::pchisq(stat, df = gl)
    p_dir <- stats::pchisq(stat, df = gl, lower.tail = FALSE)
    valor_p <- switch(
      alt,
      bilateral = min(1, 2 * min(p_esq, p_dir)),
      maior = p_dir,
      menor = p_esq
    )
    crit <- switch(
      alt,
      bilateral = stats::qchisq(c(alpha / 2, 1 - alpha / 2), df = gl),
      maior = c(NA_real_, stats::qchisq(1 - alpha, df = gl)),
      menor = c(stats::qchisq(alpha, df = gl), NA_real_)
    )
    crit_orig <- crit * h0_val / gl
    ic_bi <- c(
      gl * est_obs / stats::qchisq(1 - alpha / 2, df = gl),
      gl * est_obs / stats::qchisq(alpha / 2, df = gl)
    )
    lim_uni <- switch(
      alt,
      bilateral = NULL,
      maior = c(gl * est_obs / stats::qchisq(1 - alpha, df = gl), Inf),
      menor = c(0, gl * est_obs / stats::qchisq(alpha, df = gl))
    )
    rejeita <- switch(
      alt,
      bilateral = (stat <= crit[1]) || (stat >= crit[2]),
      maior = stat >= crit[2],
      menor = stat <= crit[1]
    )

    return(list(
      tipo = tipo, alt = alt, alpha = alpha, n = n, gl = gl,
      est_obs = est_obs, h0_val = h0_val, ep = NA_real_, stat = stat,
      valor_p = valor_p, valor_p_binom = NA_real_, valor_p_binom_r = NA_real_,
      regra_10 = NA, usa_binom = FALSE, np0 = NA_real_, nq0 = NA_real_,
      crit = crit, crit_orig = crit_orig,
      ic_bilateral = ic_bi, ic_wald = NULL, limite_unilateral = lim_uni,
      valor_p_decisao = valor_p,
      rejeita_normal = rejeita,
      rejeita = rejeita
    ))
  }

  # Média com σ conhecido (Z) ou σ desconhecido (t de Student)
  ep <- disp / sqrt(n)
  stat <- (est_obs - h0_val) / ep
  gl <- if (identical(tipo, "media_t")) n - 1L else NA_integer_

  p_esq <- if (identical(tipo, "media_t")) stats::pt(stat, df = gl) else stats::pnorm(stat)
  p_dir <- if (identical(tipo, "media_t")) stats::pt(stat, df = gl, lower.tail = FALSE) else stats::pnorm(stat, lower.tail = FALSE)
  valor_p <- switch(alt, bilateral = 2 * min(p_esq, p_dir), maior = p_dir, menor = p_esq)

  q_fn <- if (identical(tipo, "media_t")) \(pr) stats::qt(pr, df = gl) else stats::qnorm
  crit <- switch(
    alt,
    bilateral = c(q_fn(alpha / 2), q_fn(1 - alpha / 2)),
    maior = c(NA_real_, q_fn(1 - alpha)),
    menor = c(q_fn(alpha), NA_real_)
  )
  crit_orig <- h0_val + crit * ep
  ic_bi <- est_obs + c(-1, 1) * q_fn(1 - alpha / 2) * ep
  lim_uni <- switch(
    alt,
    bilateral = NULL,
    maior = c(est_obs - q_fn(1 - alpha) * ep, Inf),
    menor = c(-Inf, est_obs + q_fn(1 - alpha) * ep)
  )

  list(
    tipo = tipo, alt = alt, alpha = alpha, n = n, gl = gl,
    est_obs = est_obs, disp = disp, h0_val = h0_val, ep = ep, stat = stat,
    valor_p = valor_p, valor_p_binom = NA_real_, valor_p_binom_r = NA_real_,
    regra_10 = NA, usa_binom = FALSE, np0 = NA_real_, nq0 = NA_real_,
    crit = crit, crit_orig = crit_orig,
    ic_bilateral = ic_bi, ic_wald = NULL, limite_unilateral = lim_uni,
    valor_p_decisao = valor_p,
    rejeita_normal = valor_p <= alpha,
    rejeita = valor_p <= alpha
  )
}

# Aba 2: Erros tipo I, tipo II e poder (média normal e proporção)
presets_erros_poder <- function() {
  list(
    padrao = list(
      rotulo = tr(
        "Média normal: efeito moderado (μ₀ = 50, μ₁ = 52,5, σ = 6, n = 25)",
        "Normal mean: moderate effect (μ₀ = 50, μ₁ = 52.5, σ = 6, n = 25)"
      ),
      modelo = "media", alt = "maior", alpha = 0.05,
      mu0 = 50, mu1 = 52.5, sigma = 6, n_media = 25L,
      p0 = 1 / 3, p1 = 0.50, n_prop = 116L,
      nota = tr(
        "Com μ₀ = 50, μ₁ = 52,5, σ = 6 e n = 25 (ep = 1,2), o corte unilateral a α = 5% é x̄_c = 51,974, resultando em β = 33,0% e poder = 67,0%.",
        "With μ₀ = 50, μ₁ = 52.5, σ = 6 and n = 25 (se = 1.2), the one-sided α = 5% cutoff is x̄_c = 51.974, giving β = 33.0% and power = 67.0%."
      )
    ),
    mb_12_2_pod = list(
      rotulo = tr(
        "Morettin & Bussab Tabela 12.1: pacotes de café (μ₀ = 500, μ₁ = 515, α = 1%)",
        "Morettin & Bussab Table 12.1: coffee packs (μ₀ = 500, μ₁ = 515, α = 1%)"
      ),
      modelo = "media", alt = "bilateral", alpha = 0.01,
      mu0 = 500, mu1 = 515, sigma = 20, n_media = 16L,
      p0 = 1 / 3, p1 = 0.50, n_prop = 116L,
      nota = tr(
        "Seção 12.7 (pp. 344–345, Tabela 12.1): para H₀: μ = 500 vs. H₁: μ ≠ 500 com σ = 20, n = 16 e α = 1%, os cortes exatos são 487,12 e 512,88, o que resulta em poder π(515) = 66,4% e β(515) = 33,6% (com os cortes arredondados 487,1 e 512,9 do livro, 66,3% e 33,7%). A Tabela 12.1 tem erros de impressão: π(500) aparece como 11,0% em vez de α = 1,0%; π(502) e π(505) como 11,7% e 15,7% em vez de 1,6% e 5,7%; π(513) e β(513) como 49,0% e 51,0% em vez de 50,8% e 49,2%; e β(515), β(520) e β(525) como 34,7%, 17,9% e 10,8% em vez de 33,7%, 7,8% e 0,8%.",
        "Section 12.7 (pp. 344–345, Table 12.1): for H₀: μ = 500 vs. H₁: μ ≠ 500 with σ = 20, n = 16 and α = 1%, exact cutoffs are 487.12 and 512.88, giving power π(515) = 66.4% and β(515) = 33.6% (with the book's rounded cutoffs 487.1 and 512.9, 66.3% and 33.7%). Table 12.1 has misprints: π(500) shows as 11.0% instead of α = 1.0%; π(502) and π(505) as 11.7% and 15.7% instead of 1.6% and 5.7%; π(513) and β(513) as 49.0% and 51.0% instead of 50.8% and 49.2%; and β(515), β(520) and β(525) as 34.7%, 17.9% and 10.8% instead of 33.7%, 7.8% and 0.8%."
      )
    ),
    cb_8_3_4 = list(
      rotulo = tr(
        "Casella & Berger Ex. 8.3.4: planejamento α = 10% e poder ≥ 80% (n = 5)",
        "Casella & Berger Ex. 8.3.4: planning α = 10% and power ≥ 80% (n = 5)"
      ),
      modelo = "media", alt = "maior", alpha = 0.10,
      mu0 = 50, mu1 = 56, sigma = 6, n_media = 5L,
      p0 = 1 / 3, p1 = 0.50, n_prop = 116L,
      nota = tr(
        "Exs. 8.3.3 e 8.3.4 (seção 8.3.1): para detectar um deslocamento de 1σ (μ₁ = μ₀ + σ = 56) com α = 10% unilateral e β ≤ 20%, a equação 1,282 − √n = −0,842 pede n ≥ 4,51 (4,49 no livro, que arredonda para 1,28 e 0,84); com n = 5 inteiro, o poder chega a 83,0%.",
        "Exs. 8.3.3 and 8.3.4 (section 8.3.1): to detect a 1σ shift (μ₁ = μ₀ + σ = 56) at one-sided α = 10% with β ≤ 20%, solving 1.282 − √n = −0.842 requires n ≥ 4.51 (4.49 in the book, which rounds to 1.28 and 0.84); rounding up to n = 5 gives 83.0% power."
      )
    ),
    af_6_9 = list(
      rotulo = tr(
        "Agresti & Finlay Ex. 6.9: astrologia (proporção, π₀ = 1/3 vs. π₁ = 0,50, n = 116)",
        "Agresti & Finlay Ex. 6.9: astrology (proportion, π₀ = 1/3 vs. π₁ = 0.50, n = 116)"
      ),
      modelo = "prop", alt = "maior", alpha = 0.05,
      mu0 = 50, mu1 = 52.5, sigma = 6, n_media = 25L,
      p0 = round(1 / 3, 4), p1 = 0.50, n_prop = 116L,
      nota = tr(
        "Ex. 6.9 (seção 6.6, pp. 166–168; experimento de Carlson, 1985): sob chute aleatório π₀ = 1/3 em n = 116, ep₀ = 0,0438 e o corte unilateral a 5% é π̂_c = 0,4053 (0,405 no livro). Sob π₁ = 0,50, o erro padrão sobe para ep₁ = 0,0464, dando β = 2,1% e poder = 97,9% (0,02 e 0,98 no livro).",
        "Ex. 6.9 (section 6.6, pp. 166–168; Carlson, 1985 experiment): under random guessing π₀ = 1/3 with n = 116, se₀ = 0.0438 and the one-sided 5% cutoff is π̂_c = 0.4053 (0.405 in the book). Under π₁ = 0.50, the standard error shifts to se₁ = 0.0464, yielding β = 2.1% and power = 97.9% (0.02 and 0.98 in the book)."
      )
    ),
    livre = list(
      rotulo = tr("Valores livres", "Custom values"),
      modelo = "media", alt = "maior", alpha = 0.05,
      mu0 = 50, mu1 = 52.5, sigma = 6, n_media = 25L,
      p0 = 0.35, p1 = 0.50, n_prop = 100L,
      nota = NULL
    )
  )
}

calcular_erros_poder <- function(
  modelo = c("media", "prop"),
  theta0 = 50,
  theta1 = 52.5,
  sigma = 6,
  n = 25L,
  alpha = 0.05,
  alt = c("maior", "menor", "bilateral")
) {
  modelo <- match.arg(modelo)
  alt <- match.arg(alt)
  n <- as.integer(round(n))

  if (identical(modelo, "prop")) {
    # Trata 0,3333 do campo numérico como 1/3 exato no preset de Agresti & Finlay Ex. 6.9
    p0_uso <- if (abs(theta0 - 1 / 3) < 1e-4) 1 / 3 else theta0
    ep0 <- sqrt(p0_uso * (1 - p0_uso) / n)
    ep1 <- sqrt(theta1 * (1 - theta1) / n)
    theta0 <- p0_uso
  } else {
    ep0 <- sigma / sqrt(n)
    ep1 <- sigma / sqrt(n)
  }

  if (identical(alt, "maior")) {
    xc_inf <- -Inf
    xc_sup <- theta0 + stats::qnorm(1 - alpha) * ep0
    em_h1 <- theta1 > theta0
  } else if (identical(alt, "menor")) {
    xc_inf <- theta0 + stats::qnorm(alpha) * ep0
    xc_sup <- Inf
    em_h1 <- theta1 < theta0
  } else {
    zc <- stats::qnorm(1 - alpha / 2)
    xc_inf <- theta0 - zc * ep0
    xc_sup <- theta0 + zc * ep0
    em_h1 <- abs(theta1 - theta0) > 1e-12
  }

  p_nao_rej <- stats::pnorm(xc_sup, mean = theta1, sd = ep1) - stats::pnorm(xc_inf, mean = theta1, sd = ep1)
  p_nao_rej <- min(max(0, p_nao_rej), 1)
  poder <- 1 - p_nao_rej

  list(
    modelo = modelo, alt = alt, n = n,
    theta0 = theta0, theta1 = theta1, sigma = sigma,
    ep0 = ep0, ep1 = ep1,
    xc_inf = xc_inf, xc_sup = xc_sup,
    alpha = alpha, beta = p_nao_rej, poder = poder,
    em_h1 = em_h1,
    dist_ep0 = (theta1 - theta0) / ep0
  )
}

# Aba 3: Função poder exata (Z e t não central), comparação UMP e planejamento de n
poder_vetor_media <- function(
  mus,
  mu0 = 50,
  sigma = 6,
  n = 25L,
  alpha = 0.05,
  alt = c("bilateral", "maior", "menor"),
  dist = c("z", "t")
) {
  alt <- match.arg(alt)
  dist <- match.arg(dist)
  n <- as.integer(round(n))
  ep <- sigma / sqrt(n)
  delta <- (mus - mu0) / ep

  if (identical(dist, "z")) {
    switch(
      alt,
      maior = stats::pnorm(stats::qnorm(1 - alpha) - delta, lower.tail = FALSE),
      menor = stats::pnorm(stats::qnorm(alpha) - delta),
      bilateral = {
        zc <- stats::qnorm(1 - alpha / 2)
        stats::pnorm(zc - delta, lower.tail = FALSE) + stats::pnorm(-zc - delta)
      }
    )
  } else {
    gl <- n - 1L
    switch(
      alt,
      maior = stats::pt(stats::qt(1 - alpha, df = gl), df = gl, ncp = delta, lower.tail = FALSE),
      menor = stats::pt(stats::qt(alpha, df = gl), df = gl, ncp = delta),
      bilateral = {
        tc <- stats::qt(1 - alpha / 2, df = gl)
        stats::pt(tc, df = gl, ncp = delta, lower.tail = FALSE) + stats::pt(-tc, df = gl, ncp = delta)
      }
    )
  }
}

curva_poder_n <- function(
  mu0 = 50,
  sigma = 6,
  n = 25L,
  alpha = 0.05,
  alt = c("bilateral", "maior", "menor"),
  dist = c("z", "t"),
  n_pontos = 180L
) {
  alt <- match.arg(alt)
  dist <- match.arg(dist)
  n <- as.integer(round(n))
  ns <- sort(unique(as.integer(c(max(4L, round(n / 2)), n, n * 2L))))
  rotulos <- paste0("n = ", ns)

  ampli <- max(3.6 * sigma / sqrt(min(ns)), 4.5)
  mus <- seq(mu0 - ampli, mu0 + ampli, length.out = as.integer(n_pontos))

  dfs <- purrr::map2(ns, rotulos, \(nk, rot) {
    data.frame(
      mu = mus,
      poder = poder_vetor_media(mus, mu0 = mu0, sigma = sigma, n = nk, alpha = alpha, alt = alt, dist = dist),
      n_val = nk,
      n_rot = factor(rot, levels = rotulos),
      stringsAsFactors = FALSE
    )
  })
  purrr::list_rbind(dfs)
}

comparar_ump_bilateral <- function(
  mu0 = 50,
  sigma = 6,
  n = 25L,
  alpha = 0.05,
  dist = c("z", "t"),
  n_pontos = 180L
) {
  dist <- match.arg(dist)
  n <- as.integer(round(n))
  ampli <- max(3.6 * sigma / sqrt(n), 4.5)
  mus <- seq(mu0 - ampli, mu0 + ampli, length.out = as.integer(n_pontos))

  # Karlin-Rubin exige σ conhecido: com σ estimado (t) há parâmetro de perturbação e os rótulos não dizem UMP
  mu0_txt <- fmt_num(mu0, if (mu0 == round(mu0)) 0 else 1)
  if (identical(dist, "z")) {
    r_bi <- tr("Bilateral (UMP não viesado)", "Two-sided (UMP unbiased)")
    r_dir <- sprintf(tr("Unilateral > (UMP p/ μ > %s)", "One-sided > (UMP for μ > %s)"), mu0_txt)
    r_esq <- sprintf(tr("Unilateral < (UMP p/ μ < %s)", "One-sided < (UMP for μ < %s)"), mu0_txt)
  } else {
    r_bi <- tr("t bilateral", "Two-sided t")
    r_dir <- sprintf(tr("t unilateral > (μ > %s)", "One-sided t > (μ > %s)"), mu0_txt)
    r_esq <- sprintf(tr("t unilateral < (μ < %s)", "One-sided t < (μ < %s)"), mu0_txt)
  }
  niveis <- c(r_bi, r_dir, r_esq)

  rbind(
    data.frame(
      mu = mus,
      poder = poder_vetor_media(mus, mu0, sigma, n, alpha, "bilateral", dist),
      teste = factor(r_bi, levels = niveis),
      stringsAsFactors = FALSE
    ),
    data.frame(
      mu = mus,
      poder = poder_vetor_media(mus, mu0, sigma, n, alpha, "maior", dist),
      teste = factor(r_dir, levels = niveis),
      stringsAsFactors = FALSE
    ),
    data.frame(
      mu = mus,
      poder = poder_vetor_media(mus, mu0, sigma, n, alpha, "menor", dist),
      teste = factor(r_esq, levels = niveis),
      stringsAsFactors = FALSE
    )
  )
}

planejar_n_poder <- function(
  delta = 3,
  sigma = 6,
  alpha = 0.05,
  poder_alvo = 0.80,
  alt = c("bilateral", "maior", "menor"),
  dist = c("z", "t")
) {
  alt <- match.arg(alt)
  dist <- match.arg(dist)
  delta_abs <- abs(delta)
  mu_alvo <- if (identical(alt, "menor")) 50 - delta_abs else 50 + delta_abs

  z_alfa <- if (identical(alt, "bilateral")) stats::qnorm(1 - alpha / 2) else stats::qnorm(1 - alpha)
  z_beta <- stats::qnorm(poder_alvo)
  n_aprox_z <- ((z_alfa + z_beta) * sigma / delta_abs)^2

  n_min <- max(3L, as.integer(ceiling(n_aprox_z)) - 2L)
  # Passo incremental exato (captura cauda oposta no Z bilateral e gl = n - 1 na t não central)
  candidatos <- seq.int(n_min, max(n_min + 25L, 5000L))
  pods <- purrr::map_dbl(
    candidatos,
    \(nk) poder_vetor_media(mu_alvo, mu0 = 50, sigma = sigma, n = nk, alpha = alpha, alt = alt, dist = dist)
  )
  idx <- which(pods >= poder_alvo)[1]
  n_exato <- if (is.na(idx)) max(candidatos) else candidatos[idx]
  poder_obtido <- poder_vetor_media(mu_alvo, mu0 = 50, sigma = sigma, n = n_exato, alpha = alpha, alt = alt, dist = dist)

  list(
    delta = delta_abs, mu_alvo = mu_alvo,
    n_aprox_z = n_aprox_z, n_min = n_exato, poder_obtido = poder_obtido
  )
}

# Aba 4: Múltiplos testes (base reutilizável + Bonferroni FWER + Benjamini-Hochberg FDR + Ex. 6.8)
presets_multiplos_testes <- function() {
  list(
    nulas_20 = list(
      rotulo = tr(
        "Todas as nulas verdadeiras (m = 20, α = 5%: FWER = 64,2%)",
        "All nulls true (m = 20, α = 5%: FWER = 64.2%)"
      ),
      m = 20L, alpha = 0.05, prop_h1 = 0, delta_z = 2.0,
      nota = tr(
        "Sob independência e H₀ verdadeira nos 20 testes, P(ao menos 1 erro tipo I) = 1 − (1 − 0,05)²⁰ = 64,2%. A correção de Bonferroni usa α/20 = 0,0025 por teste e limita a FWER a ≤ 5% (exato 4,88% sob independência).",
        "Under independence with H₀ true across all 20 tests, P(at least 1 type I error) = 1 − (1 − 0.05)²⁰ = 64.2%. Bonferroni uses α/20 = 0.0025 per test and caps FWER at ≤ 5% (exact 4.88% under independence)."
      )
    ),
    af_nulas_100 = list(
      rotulo = tr(
        "Agresti & Finlay Seção 6.5: garimpagem em 100 nulas (m = 100, α = 5%)",
        "Agresti & Finlay Section 6.5: data dredging across 100 nulls (m = 100, α = 5%)"
      ),
      m = 100L, alpha = 0.05, prop_h1 = 0, delta_z = 2.0,
      nota = tr(
        "Seção 6.5 (p. 165): em 100 testes sem efeito real, esperam-se 100 × 0,05 = 5 resultados \"significantes\" apenas pelo acaso. Se os testes forem independentes, a probabilidade de ao menos um falso positivo chega a 1 − 0,95¹⁰⁰ = 99,4% (cálculo do app; o livro fica nos 5 esperados).",
        "Section 6.5 (p. 165): across 100 tests with no real effect, 100 × 0.05 = 5 \"significant\" results are expected by pure randomness. If the tests are independent, the probability of at least one false positive reaches 1 − 0.95¹⁰⁰ = 99.4% (computed by the app; the book stops at the 5 expected)."
      )
    ),
    af_6_8 = list(
      rotulo = tr(
        "Agresti & Finlay Ex. 6.8: triagem médica (10% com efeito real, poder ≈ 50%)",
        "Agresti & Finlay Ex. 6.8: medical screening (10% true effects, power ≈ 50%)"
      ),
      m = 100L, alpha = 0.05, prop_h1 = 0.10, delta_z = 1.96,
      nota = tr(
        "Ex. 6.8 (seção 6.5, Figura 6.10, pp. 165–166): quando só 10% das hipóteses têm efeito verdadeiro e cada estudo real tem poder de 50% (δ_Z ≈ 1,96 a α = 5%), em 1.000 estudos esperam-se 50 acertos e 45 erros tipo I — logo, 45 / 95 = 47,4% (47% no livro) das \"descobertas\" sem correção são falsos positivos.",
        "Ex. 6.8 (section 6.5, Figure 6.10, pp. 165–166): when only 10% of hypotheses have a real effect and each true-effect study has 50% power (δ_Z ≈ 1.96 at α = 5%), across 1,000 studies we expect 50 true positives and 45 type I errors — so 45 / 95 = 47.4% (47% in the book) of uncorrected \"discoveries\" are false positives."
      )
    ),
    misto_fdr = list(
      rotulo = tr(
        "Sinal esparso moderado: Bonferroni vs. Benjamini-Hochberg (m = 50, 20% H₁)",
        "Moderate sparse signal: Bonferroni vs. Benjamini-Hochberg (m = 50, 20% H₁)"
      ),
      m = 50L, alpha = 0.05, prop_h1 = 0.20, delta_z = 2.8,
      nota = tr(
        "Com m = 50 testes, 20% de efeitos reais (m₁ = 10) e deslocamento δ_Z = 2,8 (poder individual de 80% a α = 5%), Bonferroni protege a FWER com corte 0,0010, mas perde parte dos efeitos verdadeiros que a rampa de Benjamini e Hochberg (1995) recupera.",
        "With m = 50 tests, 20% true effects (m₁ = 10) and shift δ_Z = 2.8 (80% single-test power at α = 5%), Bonferroni protects FWER at cutoff 0.0010 yet misses real effects that Benjamini and Hochberg's (1995) step-up ramp recovers."
      )
    ),
    livre = list(
      rotulo = tr("Valores livres", "Custom values"),
      m = 20L, alpha = 0.05, prop_h1 = 0, delta_z = 2.0,
      nota = NULL
    )
  )
}

gerar_base_multiplos_testes <- function(m_max = 100L) {
  m_max <- as.integer(m_max)
  list(
    z0 = stats::rnorm(m_max),
    sinal = sample(c(-1, 1), size = m_max, replace = TRUE),
    u_prioridade = stats::runif(m_max)
  )
}

avaliar_multiplos_testes <- function(base_sim, m = 20L, alpha = 0.05, prop_h1 = 0, delta_z = 2.0) {
  m <- min(max(1L, as.integer(round(m))), length(base_sim$z0))
  m1 <- min(max(0L, as.integer(round(m * prop_h1))), m)
  m0 <- m - m1

  z0 <- base_sim$z0[seq_len(m)]
  sinal <- base_sim$sinal[seq_len(m)]
  u_pri <- base_sim$u_prioridade[seq_len(m)]

  eh_h1 <- rep(FALSE, m)
  if (m1 > 0L) {
    idx_h1 <- order(u_pri)[seq_len(m1)]
    eh_h1[idx_h1] <- TRUE
  }

  z_obs <- z0 + ifelse(eh_h1, sinal * delta_z, 0)
  ps <- 2 * stats::pnorm(-abs(z_obs))

  rej_sem <- ps <= alpha
  alpha_bonf <- alpha / m
  rej_bonf <- ps <= alpha_bonf

  # Procedimento step-up de Benjamini e Hochberg (1995): p_(k) <= (k / m) * alpha
  ord <- order(ps)
  ps_ord <- ps[ord]
  limiar_bh_ord <- (seq_len(m) / m) * alpha
  abaixo_bh <- which(ps_ord <= limiar_bh_ord)
  k_bh <- if (length(abaixo_bh) == 0L) 0L else max(abaixo_bh)
  rej_bh <- rep(FALSE, m)
  if (k_bh > 0L) rej_bh[ord[seq_len(k_bh)]] <- TRUE

  contar <- function(rej) {
    vp <- sum(rej & eh_h1)
    fp <- sum(rej & !eh_h1)
    fn <- sum(!rej & eh_h1)
    tot <- vp + fp
    c(
      rejeicoes = tot,
      falsos_pos = fp,
      verd_pos = vp,
      falsos_neg = fn,
      fdp = if (tot > 0L) fp / tot else 0
    )
  }

  zc <- stats::qnorm(1 - alpha / 2)
  poder_ind <- if (delta_z <= 0) alpha else stats::pnorm(zc - delta_z, lower.tail = FALSE) + stats::pnorm(-zc - delta_z)
  fwer_sem_teo <- if (m0 > 0L) 1 - (1 - alpha)^m0 else 0
  fwer_bonf_ind <- if (m0 > 0L) 1 - (1 - alpha_bonf)^m0 else 0
  fwer_bonf_boole <- min(1, m0 * alpha_bonf)

  df_ord <- data.frame(
    ordem = seq_len(m),
    indice_orig = ord,
    valor_p = ps_ord,
    eh_h1 = eh_h1[ord],
    limiar_bh = limiar_bh_ord,
    rej_sem = rej_sem[ord],
    rej_bonf = rej_bonf[ord],
    rej_bh = rej_bh[ord],
    stringsAsFactors = FALSE
  )

  list(
    m = m, m0 = m0, m1 = m1, alpha = alpha, prop_h1 = prop_h1, delta_z = delta_z,
    ps = ps, eh_h1 = eh_h1, df_ord = df_ord,
    alpha_bonf = alpha_bonf, k_bh = k_bh,
    corte_bh = if (k_bh > 0L) (k_bh / m) * alpha else alpha_bonf,
    poder_ind = poder_ind,
    fwer_sem_teo = fwer_sem_teo,
    fwer_bonf_ind = fwer_bonf_ind,
    fwer_bonf_boole = fwer_bonf_boole,
    sem_correcao = contar(rej_sem),
    bonferroni = contar(rej_bonf),
    bh = contar(rej_bh)
  )
}

decomposicao_falsas_descobertas <- function(n_estudos = 1000L, prop_h1 = 0.10, alpha = 0.05, poder = 0.50) {
  com_efeito <- n_estudos * prop_h1
  sem_efeito <- n_estudos - com_efeito
  verd_pos <- com_efeito * poder
  erro_ii <- com_efeito * (1 - poder)
  falso_pos <- sem_efeito * alpha
  verd_neg <- sem_efeito * (1 - alpha)
  tot_sig <- verd_pos + falso_pos
  prop_falsos_sig <- if (tot_sig > 0) falso_pos / tot_sig else 0

  list(
    n_estudos = n_estudos,
    com_efeito = com_efeito, sem_efeito = sem_efeito,
    verd_pos = verd_pos, erro_ii = erro_ii,
    falso_pos = falso_pos, verd_neg = verd_neg,
    tot_sig = tot_sig, prop_falsos_sig = prop_falsos_sig
  )
}
