# =============================================================================
# Script:  dados.R (funções puras e estimadores — Ordinais, multinomiais, Tobit e seleção)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-29 (v0.3)
#
# Entrada:
#   - utilitarios.R (tr, fmt_num, fmt_pct, paleta_modo, cores_viridis, rotulo_entenda)
# Saída:
#   - Conjuntos reais de Agresti e Finlay (Exs. 15.6 e 15.7), bases latentes
#     reutilizáveis, estimadores MLE puros (logit ordenado, logit acumulado
#     irrestrito, preditor ordinal em simplex, multinomial softmax com
#     equivalência Poisson, Tobit, censurada e truncada) e Heckit em 2 estágios
# =============================================================================

# Cartão padrão de "Cuidados" / "Watch out"
cartao_cuidados <- function(titulo, itens) {
  nomes <- names(itens)
  corpo <- purrr::map2(
    nomes,
    unname(itens),
    function(nm, txt) {
      shiny::tags$li(
        shiny::tags$strong(paste0(nm, ": ")),
        txt
      )
    }
  )
  bslib::card(
    bslib::card_header(titulo),
    bslib::card_body(
      shiny::tags$ul(class = "mb-0 ps-3", corpo)
    )
  )
}

# Referência de capítulo de livro no padrão APA (7ª ed.)
referencia_capitulo <- function(autores, ano, titulo_cap, editores, titulo_livro, paginas, editora, plural_ed = TRUE) {
  esc <- htmltools::htmlEscape
  em_txt <- tr("Em ", "In ")
  eds_txt <- if (plural_ed) tr("(Orgs.)", "(Eds.)") else tr("(Org.)", "(Ed.)")
  shiny::tags$li(shiny::HTML(paste0(
    esc(autores), " (", ano, "). ", esc(titulo_cap), ". ",
    em_txt, esc(editores), " ", eds_txt, ", <em>", esc(titulo_livro), "</em> (pp. ",
    esc(paginas), "). ", esc(editora), "."
  )))
}

# Formatação de valor-p completa ("p < 0,0001" ou "p = 0,0123"), evitando "p = < 0,0001"
sprintf_p <- function(p) {
  if (!is.finite(p)) return("p = —")
  if (p < 0.0001) return(tr("p < 0,0001", "p < 0.0001"))
  paste0("p = ", fmt_num(p, 4L))
}

# Razão inversa de Mills numericamente estável: phi(z) / Phi(z)
razao_mills <- function(z) {
  log_phi <- stats::dnorm(z, log = TRUE)
  log_Phi <- stats::pnorm(z, log.p = TRUE)
  exp(pmin(log_phi - log_Phi, 500))
}

# Logit inverso estável
inv_logit <- function(eta) {
  stats::plogis(eta)
}

# Máximo por linha de uma matriz sem usar apply()
max_linhas <- function(S) {
  do.call(pmax, as.data.frame(S))
}

# Softmax por linha com deslocamento pelo máximo
softmax_mat <- function(S) {
  m <- max_linhas(S)
  E <- exp(S - m)
  E / rowSums(E)
}

# Softmax vetorial para simplex (incrementos monotônicos)
softmax_vec <- function(eta) {
  m <- max(eta)
  e <- exp(eta - m)
  e / sum(e)
}

# Extração segura de matriz de covariância e erros-padrão da informação observada
ep_de_hessiana <- function(hess) {
  if (is.null(hess) || any(!is.finite(hess))) {
    return(list(cov = NULL, ep = rep(NA_real_, if (is.null(hess)) 0L else nrow(hess))))
  }
  cov_mat <- tryCatch(solve(hess), error = function(e) NULL)
  if (is.null(cov_mat)) {
    cov_mat <- tryCatch(solve(hess + diag(1e-6, nrow(hess))), error = function(e) NULL)
  }
  if (is.null(cov_mat)) {
    return(list(cov = NULL, ep = rep(NA_real_, nrow(hess))))
  }
  # sqrt() só sobre variâncias válidas: ifelse() avaliaria sqrt() de negativos e emitiria "NaNs produced"
  diag_v <- diag(cov_mat)
  valida <- is.finite(diag_v) & diag_v >= 0
  ep <- rep(NA_real_, length(diag_v))
  ep[valida] <- sqrt(diag_v[valida])
  list(cov = cov_mat, ep = ep)
}

# Gama ordinal de Goodman e Kruskal (Agresti e Finlay, seção 8.5) sem laços for
gamma_ordinal_tab <- function(tab) {
  nr <- nrow(tab)
  nc <- ncol(tab)
  pares <- expand.grid(i = seq_len(nr), j = seq_len(nc))
  conts <- purrr::pmap(pares, function(i, j) {
    nij <- unname(tab[i, j])
    conc <- if (i < nr && j < nc) nij * sum(tab[(i + 1L):nr, (j + 1L):nc]) else 0
    disc <- if (i < nr && j > 1L) nij * sum(tab[(i + 1L):nr, seq_len(j - 1L)]) else 0
    c(conc = unname(conc), disc = unname(disc))
  })
  tot <- purrr::reduce(conts, `+`)
  soma <- tot[["conc"]] + tot[["disc"]]
  if (soma <= 0) return(NA_real_)
  unname((tot[["conc"]] - tot[["disc"]]) / soma)
}

# Aba 1: Modelos ordinais, chances proporcionais e preditor ordinal em simplex

# Agresti e Finlay (2009, Ex. 15.6, Tabela 15.7, p. 498): GSS 2004, jovens 18-30 anos
# Ideologia política (1 = Muito liberal .. 5 = Muito conservador) por partido (x = 1 Democrata, 0 Republicano)
dados_ideologia_af <- function(agrupar_3 = FALSE) {
  dem_5 <- c(29L, 17L, 36L, 4L, 5L)
  rep_5 <- c(2L, 7L, 23L, 23L, 19L)

  if (isTRUE(agrupar_3)) {
    dem <- c(sum(dem_5[1:2]), dem_5[3L], sum(dem_5[4:5]))
    rep_c <- c(sum(rep_5[1:2]), rep_5[3L], sum(rep_5[4:5]))
    rotulos <- c(
      tr("Liberal (1)", "Liberal (1)"),
      tr("Moderado (2)", "Moderate (2)"),
      tr("Conservador (3)", "Conservative (3)")
    )
    k <- 3L
  } else {
    dem <- dem_5
    rep_c <- rep_5
    rotulos <- c(
      tr("Muito liberal (1)", "Very liberal (1)"),
      tr("Pouco liberal (2)", "Slightly liberal (2)"),
      tr("Moderado (3)", "Moderate (3)"),
      tr("Pouco conservador (4)", "Slightly conservative (4)"),
      tr("Muito conservador (5)", "Very conservative (5)")
    )
    k <- 5L
  }

  tab <- rbind(Republicano = rep_c, Democrata = dem)
  x <- c(rep(1, sum(dem)), rep(0, sum(rep_c)))
  y <- c(rep(seq_len(k), times = dem), rep(seq_len(k), times = rep_c))
  chi <- suppressWarnings(stats::chisq.test(tab, correct = FALSE))

  list(
    df = data.frame(x = x, y = as.integer(y)),
    k = k,
    rotulos = rotulos,
    tabela_contingencia = tab,
    chi2 = unname(chi$statistic),
    gl_chi2 = as.integer(unname(chi$parameter)),
    p_chi2 = chi$p.value,
    gamma_gk = gamma_ordinal_tab(tab)
  )
}

gerar_base_ordinal <- function(n_max = 600L, semente = NULL) {
  if (!is.null(semente)) {
    return(withr::with_seed(semente, gerar_base_ordinal(n_max = n_max, semente = NULL)))
  }
  n_max <- as.integer(n_max)
  list(
    n_max = n_max,
    x = stats::rnorm(n_max, mean = 0, sd = 1),
    e = stats::rlogis(n_max, location = 0, scale = 1),
    u_pred = stats::runif(n_max)
  )
}

construir_dados_ordinal <- function(base, n = NULL, beta = 1.2, espalhamento = 1.0, violacao_po = 0.0, k = 4L) {
  k <- as.integer(k)
  stopifnot(k >= 3L, k <= 5L)
  n_ef <- if (is.null(n)) length(base$x) else min(as.integer(n), length(base$x))
  idx <- seq_len(n_ef)
  x <- base$x[idx]
  e <- base$e[idx]

  cortes_base <- seq(-1.3, 1.3, length.out = k - 1L) * espalhamento
  betas_j <- if (abs(violacao_po) > 1e-8) {
    seq(beta - violacao_po, beta + violacao_po, length.out = k - 1L)
  } else {
    rep(beta, k - 1L)
  }

  u <- stats::plogis(e)
  prob_cum_mat <- purrr::map(
    seq_len(k - 1L),
    function(j) stats::plogis(cortes_base[j] - betas_j[j] * x)
  ) |>
    do.call(what = cbind)

  if (ncol(prob_cum_mat) > 1L) {
    prob_cum_mat <- purrr::reduce(
      seq.int(2L, ncol(prob_cum_mat)),
      function(mat, j) {
        mat[, j] <- pmax(mat[, j], mat[, j - 1L] + 1e-6)
        mat[, j] <- pmin(mat[, j], 1 - 1e-6)
        mat
      },
      .init = prob_cum_mat
    )
  }

  y <- rowSums(u > prob_cum_mat) + 1L
  data.frame(x = x, y = as.integer(y))
}

# MLE do modelo de chances proporcionais: logit P(y <= j | x) = alpha_j - beta * x
ajustar_logit_ordinal <- function(x, y, k = 4L) {
  k <- as.integer(k)
  n_cortes <- k - 1L
  y_int <- as.integer(y)
  n <- length(y_int)

  p_cum <- cumsum(tabulate(y_int, nbins = k))[-k] / n
  p_cum <- pmin(pmax(p_cum, 0.02), 0.98)
  alfa_ini <- stats::qlogis(p_cum)
  gama_ini <- c(alfa_ini[1L], log(pmax(diff(alfa_ini), 0.05)))
  theta_ini <- c(gama_ini, 0.0)

  nll <- function(theta) {
    gama <- theta[seq_len(n_cortes)]
    beta <- theta[n_cortes + 1L]
    alfa <- cumsum(c(gama[1L], exp(gama[-1L])))

    p_inf <- ifelse(
      y_int == 1L,
      0.0,
      stats::plogis(alfa[pmax(y_int - 1L, 1L)] - beta * x)
    )
    p_sup <- ifelse(
      y_int == k,
      1.0,
      stats::plogis(alfa[pmin(y_int, n_cortes)] - beta * x)
    )
    prob <- pmax(p_sup - p_inf, 1e-12)
    -sum(log(prob))
  }

  opt <- stats::optim(
    par = theta_ini,
    fn = nll,
    method = "BFGS",
    hessian = TRUE,
    control = list(maxit = 500L, reltol = 1e-10)
  )

  gama_hat <- opt$par[seq_len(n_cortes)]
  beta_hat <- unname(opt$par[n_cortes + 1L])
  alfa_hat <- cumsum(c(gama_hat[1L], exp(gama_hat[-1L])))

  res_h <- ep_de_hessiana(opt$hessian)
  se_beta <- res_h$ep[n_cortes + 1L]

  # Método Delta (Casella e Berger, Teo. 10.1.12 e eq. 10.1.7) sem superatribuição
  escala_g <- c(1.0, if (n_cortes > 1L) exp(gama_hat[-1L]) else numeric(0))
  tri_inf <- outer(seq_len(n_cortes), seq_len(n_cortes), `>=`)
  J_alfa <- sweep(tri_inf * 1.0, 2L, escala_g, `*`)

  se_alfa <- if (!is.null(res_h$cov)) {
    cov_g <- res_h$cov[seq_len(n_cortes), seq_len(n_cortes), drop = FALSE]
    sqrt(pmax(diag(J_alfa %*% cov_g %*% t(J_alfa)), 0))
  } else {
    rep(NA_real_, n_cortes)
  }

  cont_y <- tabulate(y_int, nbins = k)
  p_marg <- cont_y / n
  ll_nulo <- sum(cont_y * log(pmax(p_marg, 1e-12)))
  ll_mod <- -opt$value
  lrt <- max(0, 2 * (ll_mod - ll_nulo))
  p_lrt <- stats::pchisq(lrt, df = 1L, lower.tail = FALSE)
  pseudo_r2 <- if (ll_nulo < 0) 1 - ll_mod / ll_nulo else NA_real_

  z_b <- if (is.finite(se_beta) && se_beta > 0) beta_hat / se_beta else NA_real_
  or_ic <- if (is.finite(se_beta) && se_beta > 0) {
    exp(-beta_hat + c(-1, 1) * stats::qnorm(0.975) * se_beta)
  } else {
    c(NA_real_, NA_real_)
  }

  mqo <- stats::lm(y_int ~ x)

  list(
    k = k,
    alfa = alfa_hat,
    se_alfa = se_alfa,
    beta = beta_hat,
    se_beta = se_beta,
    z_beta = z_b,
    wald_beta = if (is.finite(z_b)) z_b^2 else NA_real_,
    p_wald = if (is.finite(z_b)) 2 * stats::pnorm(-abs(z_b)) else NA_real_,
    or_acumulado = exp(-beta_hat),
    or_ic = or_ic,
    log_lik = ll_mod,
    ll_nulo = ll_nulo,
    m2ll_nulo = -2 * ll_nulo,
    m2ll_mod = -2 * ll_mod,
    lrt = lrt,
    p_lrt = p_lrt,
    pseudo_r2 = pseudo_r2,
    mqo = mqo,
    convergiu = opt$convergence == 0L
  )
}

# Logits binários separados (para visualização) + MLE multinomial acumulado irrestrito (para LRT válido de PO)
ajustar_logit_nao_proporcional <- function(x, y, k = 4L, mod_po = NULL) {
  k <- as.integer(k)
  y_int <- as.integer(y)
  n_cortes <- k - 1L
  if (is.null(mod_po)) {
    mod_po <- ajustar_logit_ordinal(x, y_int, k = k)
  }

  modelos <- purrr::map(seq_len(n_cortes), function(j) {
    yj <- as.integer(y_int <= j)
    m <- suppressWarnings(stats::glm(yj ~ x, family = stats::binomial(link = "logit")))
    cf <- stats::coef(summary(m))
    data.frame(
      corte = j,
      alfa = unname(cf[1L, 1L]),
      beta = -unname(cf[2L, 1L]),
      se_beta = unname(cf[2L, 2L]),
      stringsAsFactors = FALSE
    )
  }) |>
    purrr::list_rbind()

  p_cum_sep <- purrr::map(seq_len(n_cortes), function(j) {
    stats::plogis(modelos$alfa[j] - modelos$beta[j] * x)
  }) |>
    do.call(what = cbind)

  cruzou_sep <- if (n_cortes > 1L) {
    any(purrr::map_lgl(seq.int(2L, n_cortes), function(j) any(p_cum_sep[, j] <= p_cum_sep[, j - 1L])))
  } else {
    FALSE
  }

  # MLE conjunto do modelo de logits acumulados sem chances proporcionais,
  # inicializado na solução de chances proporcionais (garante aninhamento ll_ur >= ll_PO)
  par_po <- c(mod_po$alfa, rep(mod_po$beta, n_cortes))
  nll_ur <- function(theta) {
    alfas <- theta[seq_len(n_cortes)]
    betas <- theta[n_cortes + seq_len(n_cortes)]
    eta_mat <- sweep(-outer(x, betas, `*`), 2L, alfas, `+`)
    q_mat <- stats::plogis(eta_mat)
    if (n_cortes > 1L) {
      diffs <- q_mat[, -1L, drop = FALSE] - q_mat[, -n_cortes, drop = FALSE]
      if (any(diffs <= 1e-9)) return(1e10 + 1e6 * sum(pmax(1e-9 - diffs, 0)))
    }
    p_inf <- ifelse(y_int == 1L, 0.0, q_mat[cbind(seq_along(y_int), pmax(y_int - 1L, 1L))])
    p_sup <- ifelse(y_int == k, 1.0, q_mat[cbind(seq_along(y_int), pmin(y_int, n_cortes))])
    prob <- p_sup - p_inf
    if (any(prob <= 1e-12)) return(1e10)
    -sum(log(prob))
  }

  opt_ur <- tryCatch(
    stats::optim(
      par = par_po,
      fn = nll_ur,
      method = "BFGS",
      control = list(maxit = 600L, reltol = 1e-10)
    ),
    error = function(e) NULL
  )

  ll_ur <- if (!is.null(opt_ur) && is.finite(opt_ur$value) && (-opt_ur$value >= mod_po$log_lik - 1e-6)) {
    max(-opt_ur$value, mod_po$log_lik)
  } else {
    mod_po$log_lik
  }
  gl_po <- k - 2L
  lrt_po <- max(0, 2 * (ll_ur - mod_po$log_lik))
  p_po <- stats::pchisq(lrt_po, df = gl_po, lower.tail = FALSE)

  tabela_ur <- if (!is.null(opt_ur) && is.finite(opt_ur$value) && opt_ur$value < 1e9) {
    data.frame(
      corte = seq_len(n_cortes),
      alfa = opt_ur$par[seq_len(n_cortes)],
      beta = opt_ur$par[n_cortes + seq_len(n_cortes)]
    )
  } else {
    modelos[, c("corte", "alfa", "beta")]
  }

  list(
    tabela = modelos,
    tabela_ur = tabela_ur,
    log_lik = ll_ur,
    lrt_po = lrt_po,
    gl_po = gl_po,
    p_po = p_po,
    cruzou = cruzou_sep,
    p_cum = p_cum_sep
  )
}

predizer_ordinal <- function(mod, x_grid) {
  k <- mod$k
  n_cortes <- k - 1L
  p_cum <- purrr::map(seq_len(n_cortes), function(j) {
    stats::plogis(mod$alfa[j] - mod$beta * x_grid)
  }) |>
    do.call(what = cbind)

  meio <- if (n_cortes > 1L) {
    p_cum[, -1L, drop = FALSE] - p_cum[, -n_cortes, drop = FALSE]
  } else {
    matrix(numeric(0), nrow = length(x_grid), ncol = 0L)
  }
  p_cat <- cbind(p_cum[, 1L], meio, 1 - p_cum[, n_cortes])

  list(x = x_grid, p_cum = p_cum, p_cat = p_cat)
}

# Preditor categórico ordenado monotônico em simplex (McElreath, seção 12.4; Bürkner e Charpentier, 2020)
construir_dados_preditor_ordinal <- function(base, n = 350L, beta_e = 1.8, concentracao_salto = 0.75, k = 4L) {
  k <- as.integer(k)
  n_ef <- min(as.integer(n), length(base$u_pred))
  idx <- seq_len(n_ef)
  # 5 níveis ordinais (ex.: escolaridade 1..5)
  e_ord <- pmin(5L, as.integer(floor(base$u_pred[idx] * 5)) + 1L)
  resto <- (1 - concentracao_salto) / 3
  delta_true <- c(resto, resto, concentracao_salto, resto)
  cum_true <- c(0, cumsum(delta_true))

  cortes <- seq(-0.6, 1.8, length.out = k - 1L)
  phi <- beta_e * cum_true[e_ord]
  u <- stats::plogis(base$e[idx])
  prob_cum <- purrr::map(seq_len(k - 1L), function(j) stats::plogis(cortes[j] - phi)) |>
    do.call(what = cbind)
  y <- rowSums(u > prob_cum) + 1L

  list(
    df = data.frame(e_ord = e_ord, e_norm = (e_ord - 1) / 4, y = as.integer(y)),
    delta_true = delta_true,
    cum_true = cum_true,
    beta_true = beta_e,
    k = k
  )
}

ajustar_preditor_ordinal_simplex <- function(e_ord, y, m_niveis = 5L, k = 4L) {
  k <- as.integer(k)
  m_niveis <- as.integer(m_niveis)
  n_cortes <- k - 1L
  n_inc <- m_niveis - 1L
  y_int <- as.integer(y)
  e_int <- as.integer(e_ord)
  e_norm <- (e_int - 1) / (m_niveis - 1)

  # 1. Modelo linearizado nos escores normalizados em [0, 1] (análogo a m12.7 de McElreath)
  mod_lin <- ajustar_logit_ordinal(e_norm, y_int, k = k)

  # 2. Modelo monotônico com simplex delta = softmax(c(0, eta)) (análogo a m12.6)
  gama_ini <- c(mod_lin$alfa[1L], if (n_cortes > 1L) log(pmax(diff(mod_lin$alfa), 0.05)) else numeric(0))
  theta_ini <- c(gama_ini, mod_lin$beta, rep(0, n_inc - 1L))

  nll_mono <- function(theta) {
    gama <- theta[seq_len(n_cortes)]
    beta_e <- theta[n_cortes + 1L]
    eta_d <- c(0, theta[(n_cortes + 2L):length(theta)])
    alfa <- cumsum(c(gama[1L], if (n_cortes > 1L) exp(gama[-1L]) else numeric(0)))
    delta <- softmax_vec(eta_d)
    cum_d <- c(0, cumsum(delta))
    phi <- beta_e * cum_d[e_int]

    p_inf <- ifelse(y_int == 1L, 0.0, stats::plogis(alfa[pmax(y_int - 1L, 1L)] - phi))
    p_sup <- ifelse(y_int == k, 1.0, stats::plogis(alfa[pmin(y_int, n_cortes)] - phi))
    -sum(log(pmax(p_sup - p_inf, 1e-12)))
  }

  opt <- stats::optim(
    par = theta_ini,
    fn = nll_mono,
    method = "BFGS",
    hessian = TRUE,
    control = list(maxit = 600L, reltol = 1e-10)
  )

  gama_h <- opt$par[seq_len(n_cortes)]
  alfa_h <- cumsum(c(gama_h[1L], if (n_cortes > 1L) exp(gama_h[-1L]) else numeric(0)))
  beta_h <- unname(opt$par[n_cortes + 1L])
  eta_h <- c(0, opt$par[(n_cortes + 2L):length(opt$par)])
  delta_h <- softmax_vec(eta_h)
  cum_h <- c(0, cumsum(delta_h))

  res_h <- ep_de_hessiana(opt$hessian)
  se_beta_h <- res_h$ep[n_cortes + 1L]

  ll_mono <- max(-opt$value, mod_lin$log_lik)
  lrt_mono <- max(0, 2 * (ll_mono - mod_lin$log_lik))
  gl_mono <- n_inc - 1L
  p_mono <- stats::pchisq(lrt_mono, df = gl_mono, lower.tail = FALSE)

  list(
    k = k,
    m_niveis = m_niveis,
    alfa = alfa_h,
    beta_simplex = beta_h,
    se_simplex = se_beta_h,
    delta = delta_h,
    cum_delta = cum_h,
    log_lik_simplex = ll_mono,
    mod_linear = mod_lin,
    lrt_vs_linear = lrt_mono,
    gl_vs_linear = gl_mono,
    p_vs_linear = p_mono,
    convergiu = opt$convergence == 0L
  )
}

# Aba 2: Resposta multinomial, softmax e equivalência com regressão log-linear de Poisson

# Agresti e Finlay (2009, Ex. 15.7, Tabela 15.9, pp. 501-502): Crença em vida após a morte (GSS, n = 991)
dados_vida_apos_morte_af <- function() {
  data.frame(
    grupo = c(
      tr("Negra / Feminino", "Black / Female"),
      tr("Negra / Masculino", "Black / Male"),
      tr("Branca / Feminino", "White / Female"),
      tr("Branca / Masculino", "White / Male")
    ),
    negra = c(1, 1, 0, 0),
    fem   = c(1, 0, 1, 0),
    sim   = c(64L, 25L, 371L, 250L),
    indec = c(9L, 5L, 49L, 45L),
    nao   = c(15L, 13L, 74L, 71L),
    stringsAsFactors = FALSE
  )
}

ajustar_vida_apos_morte_af <- function(ref = 3L) {
  ref <- as.integer(ref)
  outras <- setdiff(1:3, ref)
  tab <- dados_vida_apos_morte_af()
  Y <- as.matrix(tab[, c("sim", "indec", "nao")])
  X <- cbind(1, tab$fem, tab$negra)
  n_tot <- sum(Y)

  ajustar_sub <- function(X_sub) {
    p <- ncol(X_sub)
    tot_g <- rowSums(Y)
    nll <- function(theta) {
      B1 <- theta[seq_len(p)]
      B2 <- theta[p + seq_len(p)]
      S <- matrix(0, nrow = nrow(X_sub), ncol = 3L)
      S[, outras[1L]] <- as.vector(X_sub %*% B1)
      S[, outras[2L]] <- as.vector(X_sub %*% B2)
      m <- max_linhas(S)
      lse <- m + log(rowSums(exp(S - m)))
      log_P <- S - lse
      -sum(Y * log_P)
    }
    gr <- function(theta) {
      B1 <- theta[seq_len(p)]
      B2 <- theta[p + seq_len(p)]
      S <- matrix(0, nrow = nrow(X_sub), ncol = 3L)
      S[, outras[1L]] <- as.vector(X_sub %*% B1)
      S[, outras[2L]] <- as.vector(X_sub %*% B2)
      P <- softmax_mat(S)
      g1 <- as.vector(crossprod(X_sub, tot_g * P[, outras[1L]] - Y[, outras[1L]]))
      g2 <- as.vector(crossprod(X_sub, tot_g * P[, outras[2L]] - Y[, outras[2L]]))
      c(g1, g2)
    }
    stats::optim(
      par = rep(0, 2L * p),
      fn = nll,
      gr = gr,
      method = "BFGS",
      hessian = TRUE,
      control = list(maxit = 600L, reltol = 1e-13)
    )
  }

  opt_full <- ajustar_sub(X)
  opt_sem_sexo <- ajustar_sub(X[, c(1L, 3L), drop = FALSE])
  opt_sem_raca <- ajustar_sub(X[, c(1L, 2L), drop = FALSE])

  res_h <- ep_de_hessiana(opt_full$hessian)
  B1 <- opt_full$par[1:3]
  B2 <- opt_full$par[4:6]
  ep1 <- res_h$ep[1:3]
  ep2 <- res_h$ep[4:6]

  S_hat <- matrix(0, nrow = 4L, ncol = 3L)
  S_hat[, outras[1L]] <- as.vector(X %*% B1)
  S_hat[, outras[2L]] <- as.vector(X %*% B2)
  P_hat <- softmax_mat(S_hat)
  tot_lin <- rowSums(Y)
  fe <- P_hat * tot_lin

  # Deviance G² vs. modelo saturado (4 grupos x 2 gl = 8 vs. 6 parâmetros -> gl = 2)
  ll_mod <- -opt_full$value
  p_marg <- colSums(Y) / n_tot
  ll_nulo <- sum(colSums(Y) * log(pmax(p_marg, 1e-12)))
  P_obs <- Y / tot_lin
  g2 <- 2 * sum(ifelse(Y > 0, Y * log(P_obs / pmax(P_hat, 1e-12)), 0))
  x2 <- sum((Y - fe)^2 / pmax(fe, 1e-12))
  gl_gof <- 2L
  p_g2 <- stats::pchisq(g2, df = gl_gof, lower.tail = FALSE)

  lrt_sexo <- max(0, 2 * (ll_mod - (-opt_sem_sexo$value)))
  p_sexo <- stats::pchisq(lrt_sexo, df = 2L, lower.tail = FALSE)
  lrt_raca <- max(0, 2 * (ll_mod - (-opt_sem_raca$value)))
  p_raca <- stats::pchisq(lrt_raca, df = 2L, lower.tail = FALSE)
  lrt_conj <- max(0, 2 * (ll_mod - ll_nulo))
  p_conj <- stats::pchisq(lrt_conj, df = 4L, lower.tail = FALSE)

  # Equivalência Multinomial-Poisson (Gelman et al., seção 16.6, eq. 16.14; McElreath, seção 11.3.3; A&F, seção 15.7)
  nomes_cat <- c("sim", "indec", "nao")
  df_pois <- data.frame(
    grp = factor(rep(1:4, times = 3L)),
    fem = rep(tab$fem, times = 3L),
    negra = rep(tab$negra, times = 3L),
    cat = stats::relevel(factor(rep(nomes_cat, each = 4L), levels = nomes_cat), ref = nomes_cat[ref]),
    y = as.vector(Y)
  )
  mod_pois <- stats::glm(
    y ~ grp + cat + cat:(fem + negra),
    family = stats::poisson(link = "log"),
    data = df_pois,
    control = stats::glm.control(epsilon = 1e-12, maxit = 50L)
  )
  fe_pois <- matrix(stats::fitted(mod_pois), nrow = 4L, ncol = 3L)
  diff_max_fe_pois <- max(abs(fe - fe_pois))

  tabela_eq <- data.frame(
    categoria = c(outras[1L], outras[2L]),
    alpha = c(B1[1L], B2[1L]),
    se_alpha = c(ep1[1L], ep2[1L]),
    b_fem = c(B1[2L], B2[2L]),
    se_fem = c(ep1[2L], ep2[2L]),
    b_negra = c(B1[3L], B2[3L]),
    se_negra = c(ep1[3L], ep2[3L]),
    stringsAsFactors = FALSE
  )

  probs_grupos <- data.frame(
    grupo = tab$grupo,
    n_grupo = tot_lin,
    p1 = P_hat[, 1L],
    p2 = P_hat[, 2L],
    p3 = P_hat[, 3L],
    o1 = P_obs[, 1L],
    o2 = P_obs[, 2L],
    o3 = P_obs[, 3L],
    stringsAsFactors = FALSE
  )

  list(
    ref = ref,
    outras = outras,
    n = n_tot,
    tabela = tabela_eq,
    probs_grupos = probs_grupos,
    fe = fe,
    log_lik = ll_mod,
    ll_nulo = ll_nulo,
    lrt = lrt_conj,
    p_lrt = p_conj,
    lrt_sexo = lrt_sexo,
    p_sexo = p_sexo,
    lrt_raca = lrt_raca,
    p_raca = p_raca,
    g2 = g2,
    x2 = x2,
    gl_gof = gl_gof,
    p_g2 = p_g2,
    g2_poisson = mod_pois$deviance,
    diff_max_fe_pois = diff_max_fe_pois,
    pseudo_r2 = 1 - ll_mod / ll_nulo,
    convergiu = opt_full$convergence == 0L
  )
}

gerar_base_multinomial <- function(n_max = 600L, semente = NULL) {
  if (!is.null(semente)) {
    return(withr::with_seed(semente, gerar_base_multinomial(n_max = n_max, semente = NULL)))
  }
  n_max <- as.integer(n_max)
  gumbel <- function(m) -log(-log(stats::runif(m, min = 1e-12, max = 1 - 1e-12)))
  list(
    n_max = n_max,
    x = stats::rnorm(n_max, mean = 0, sd = 1),
    x_alt = matrix(stats::rnorm(n_max * 3L, mean = 0, sd = 1), nrow = n_max, ncol = 3L),
    eps = matrix(gumbel(n_max * 3L), nrow = n_max, ncol = 3L)
  )
}

construir_dados_multinomial_ind <- function(base, n = NULL, alpha1 = -0.3, alpha2 = 0.2, beta1 = -1.4, beta2 = 0.9) {
  n_ef <- if (is.null(n)) length(base$x) else min(as.integer(n), length(base$x))
  idx <- seq_len(n_ef)
  x <- base$x[idx]
  S <- cbind(
    alpha1 + beta1 * x,
    alpha2 + beta2 * x,
    0.0
  )
  y <- max.col(S + base$eps[idx, , drop = FALSE], ties.method = "first")
  probs <- softmax_mat(S)
  list(
    df = data.frame(x = x, y = as.integer(y)),
    probs_verdadeiras = probs
  )
}

construir_dados_multinomial_alt <- function(base, n = NULL, alpha1 = 0.0, alpha2 = 0.2, beta_attr = 1.2) {
  n_ef <- if (is.null(n)) nrow(base$x_alt) else min(as.integer(n), nrow(base$x_alt))
  idx <- seq_len(n_ef)
  xa <- base$x_alt[idx, , drop = FALSE]
  S <- cbind(
    alpha1 + beta_attr * xa[, 1L],
    alpha2 + beta_attr * xa[, 2L],
    beta_attr * xa[, 3L]
  )
  y <- max.col(S + base$eps[idx, , drop = FALSE], ties.method = "first")
  list(
    df = data.frame(
      x1 = xa[, 1L],
      x2 = xa[, 2L],
      x3 = xa[, 3L],
      y = as.integer(y)
    ),
    x_alt = xa
  )
}

ajustar_multinomial_ind <- function(x, y, ref = 3L) {
  ref <- as.integer(ref)
  outras <- setdiff(1:3, ref)
  y_int <- as.integer(y)
  n <- length(y_int)

  nll <- function(theta) {
    a1 <- theta[1L]; b1 <- theta[2L]
    a2 <- theta[3L]; b2 <- theta[4L]
    S <- matrix(0, nrow = n, ncol = 3L)
    S[, outras[1L]] <- a1 + b1 * x
    S[, outras[2L]] <- a2 + b2 * x
    m <- max_linhas(S)
    lse <- m + log(rowSums(exp(S - m)))
    ll_i <- S[cbind(seq_len(n), y_int)] - lse
    -sum(ll_i)
  }

  opt <- stats::optim(
    par = rep(0, 4L),
    fn = nll,
    method = "BFGS",
    hessian = TRUE,
    control = list(maxit = 500L, reltol = 1e-10)
  )

  res_h <- ep_de_hessiana(opt$hessian)
  cont_y <- tabulate(y_int, nbins = 3L)
  tab_freq <- cont_y / n
  ll_nulo <- sum(cont_y * log(pmax(tab_freq, 1e-12)))
  ll_mod <- -opt$value
  lrt <- max(0, 2 * (ll_mod - ll_nulo))
  p_lrt <- stats::pchisq(lrt, df = 2L, lower.tail = FALSE)
  pseudo_r2 <- if (ll_nulo < 0) 1 - ll_mod / ll_nulo else NA_real_

  tabela <- data.frame(
    categoria = c(outras[1L], outras[2L]),
    alpha = c(opt$par[1L], opt$par[3L]),
    se_alpha = c(res_h$ep[1L], res_h$ep[3L]),
    beta = c(opt$par[2L], opt$par[4L]),
    se_beta = c(res_h$ep[2L], res_h$ep[4L]),
    stringsAsFactors = FALSE
  )

  list(
    ref = ref,
    outras = outras,
    tabela = tabela,
    log_lik = ll_mod,
    ll_nulo = ll_nulo,
    lrt = lrt,
    p_lrt = p_lrt,
    pseudo_r2 = pseudo_r2,
    convergiu = opt$convergence == 0L
  )
}

ajustar_multinomial_alt <- function(x_alt, y, ref = 3L) {
  ref <- as.integer(ref)
  outras <- setdiff(1:3, ref)
  y_int <- as.integer(y)
  n <- length(y_int)

  nll <- function(theta) {
    a1 <- theta[1L]; a2 <- theta[2L]; b <- theta[3L]
    S <- b * x_alt
    S[, outras[1L]] <- S[, outras[1L]] + a1
    S[, outras[2L]] <- S[, outras[2L]] + a2
    m <- max_linhas(S)
    lse <- m + log(rowSums(exp(S - m)))
    ll_i <- S[cbind(seq_len(n), y_int)] - lse
    -sum(ll_i)
  }

  opt <- stats::optim(
    par = rep(0, 3L),
    fn = nll,
    method = "BFGS",
    hessian = TRUE,
    control = list(maxit = 500L, reltol = 1e-10)
  )

  res_h <- ep_de_hessiana(opt$hessian)
  cont_y <- tabulate(y_int, nbins = 3L)
  tab_freq <- cont_y / n
  ll_nulo <- sum(cont_y * log(pmax(tab_freq, 1e-12)))
  ll_mod <- -opt$value
  lrt <- max(0, 2 * (ll_mod - ll_nulo))
  p_lrt <- stats::pchisq(lrt, df = 1L, lower.tail = FALSE)
  pseudo_r2 <- if (ll_nulo < 0) 1 - ll_mod / ll_nulo else NA_real_

  list(
    ref = ref,
    outras = outras,
    alfa = c(opt$par[1L], opt$par[2L]),
    se_alfa = c(res_h$ep[1L], res_h$ep[2L]),
    beta = unname(opt$par[3L]),
    se_beta = res_h$ep[3L],
    log_lik = ll_mod,
    ll_nulo = ll_nulo,
    lrt = lrt,
    p_lrt = p_lrt,
    pseudo_r2 = pseudo_r2,
    convergiu = opt$convergence == 0L
  )
}

predizer_multinomial_ind <- function(mod, x_grid) {
  S <- matrix(0, nrow = length(x_grid), ncol = 3L)
  S[, mod$outras[1L]] <- mod$tabela$alpha[1L] + mod$tabela$beta[1L] * x_grid
  S[, mod$outras[2L]] <- mod$tabela$alpha[2L] + mod$tabela$beta[2L] * x_grid
  probs <- softmax_mat(S)
  data.frame(x = x_grid, p1 = probs[, 1L], p2 = probs[, 2L], p3 = probs[, 3L])
}

predizer_multinomial_alt <- function(mod, x_foco_grid, alt_foco = 1L) {
  alt_foco <- as.integer(alt_foco)
  X <- matrix(0, nrow = length(x_foco_grid), ncol = 3L)
  X[, alt_foco] <- x_foco_grid
  S <- mod$beta * X
  S[, mod$outras[1L]] <- S[, mod$outras[1L]] + mod$alfa[1L]
  S[, mod$outras[2L]] <- S[, mod$outras[2L]] + mod$alfa[2L]
  probs <- softmax_mat(S)
  data.frame(x = x_foco_grid, p1 = probs[, 1L], p2 = probs[, 2L], p3 = probs[, 3L])
}

# Aba 3: Solução de canto (Tobit), duas partes (Cragg), censura à direita e truncamento

gerar_base_tobit <- function(n_max = 600L, semente = NULL) {
  if (!is.null(semente)) {
    return(withr::with_seed(semente, gerar_base_tobit(n_max = n_max, semente = NULL)))
  }
  n_max <- as.integer(n_max)
  list(
    n_max = n_max,
    x = stats::rnorm(n_max, mean = 0, sd = 1),
    u = stats::rnorm(n_max, mean = 0, sd = 1),
    v_part = stats::rnorm(n_max, mean = 0, sd = 1)
  )
}

construir_dados_tobit <- function(base, n = NULL, b0 = 0.5, b1 = 1.5, sigma = 1.5,
                                  limite_c = 2.0, tipo = "canto", desvio_hurdle = 0.0) {
  n_ef <- if (is.null(n)) length(base$x) else min(as.integer(n), length(base$x))
  idx <- seq_len(n_ef)
  x <- base$x[idx]
  u <- base$u[idx]
  y_star <- b0 + b1 * x + sigma * u

  if (identical(tipo, "canto")) {
    if (abs(desvio_hurdle) > 1e-8) {
      # Processo em duas partes (Cragg, 1971): participação tem inclinação distinta de b1/sigma
      g0 <- b0 / sigma
      g1 <- (b1 / sigma) + desvio_hurdle
      participa <- (g0 + g1 * x + base$v_part[idx]) > 0
      # Intensidade estritamente positiva quando participa (normal truncada em 0 via pmax suave/rejeição inversa)
      p_min <- stats::pnorm(-(b0 + b1 * x) / sigma)
      u_pos <- stats::qnorm(pmin(pmax(p_min + (1 - p_min) * stats::pnorm(u), 1e-10), 1 - 1e-10))
      y_pos <- pmax(1e-4, b0 + b1 * x + sigma * u_pos)
      y_obs <- ifelse(participa, y_pos, 0.0)
      data.frame(x = x, y_star = y_star, y = y_obs, cens = as.integer(!participa))
    } else {
      y_obs <- pmax(0, y_star)
      data.frame(x = x, y_star = y_star, y = y_obs, cens = as.integer(y_star <= 0))
    }
  } else if (identical(tipo, "censura")) {
    y_obs <- pmin(y_star, limite_c)
    data.frame(x = x, y_star = y_star, y = y_obs, cens = as.integer(y_star >= limite_c))
  } else {
    keep <- y_star <= limite_c
    data.frame(x = x[keep], y_star = y_star[keep], y = y_star[keep], cens = 0L)
  }
}

ajustar_tobit <- function(x, y) {
  idx0 <- y <= 0
  idx1 <- !idx0

  nll <- function(theta) {
    b0 <- theta[1L]; b1 <- theta[2L]; sig <- exp(theta[3L])
    xb <- b0 + b1 * x
    ll0 <- if (any(idx0)) sum(stats::pnorm(-xb[idx0] / sig, log.p = TRUE)) else 0
    ll1 <- if (any(idx1)) {
      sum(stats::dnorm((y[idx1] - xb[idx1]) / sig, log = TRUE) - log(sig))
    } else {
      0
    }
    -(ll0 + ll1)
  }

  mqo <- stats::lm(y ~ x)
  mqo_pos <- if (sum(idx1) >= 3L) stats::lm(y[idx1] ~ x[idx1]) else NULL
  sig_ini <- max(stats::sigma(mqo), 0.2)
  opt <- stats::optim(
    par = c(unname(stats::coef(mqo)[1L]), unname(stats::coef(mqo)[2L]), log(sig_ini)),
    fn = nll,
    method = "BFGS",
    hessian = TRUE,
    control = list(maxit = 500L, reltol = 1e-10)
  )

  b0_h <- unname(opt$par[1L])
  b1_h <- unname(opt$par[2L])
  sig_h <- unname(exp(opt$par[3L]))
  res_h <- ep_de_hessiana(opt$hessian)
  se_b0 <- res_h$ep[1L]
  se_b1 <- res_h$ep[2L]
  se_sig <- if (is.finite(res_h$ep[3L])) sig_h * res_h$ep[3L] else NA_real_

  xb_h <- b0_h + b1_h * x
  escala_ape <- mean(stats::pnorm(xb_h / sig_h))
  ape_b1 <- escala_ape * b1_h
  pea_b1 <- stats::pnorm((b0_h + b1_h * mean(x)) / sig_h) * b1_h

  # Efeito parcial médio sobre E(y | y > 0, x) (Wooldridge, eq. 17.26)
  c_vec <- xb_h / sig_h
  lam_vec <- razao_mills(c_vec)
  fator_cond <- 1 - lam_vec * (c_vec + lam_vec)
  ape_cond <- mean(fator_cond) * b1_h

  # Checagem de adequação (Wooldridge, seção 17.2, p. 603): Tobit beta_1/sigma vs. Probit de 1[y > 0]
  probit_info <- tryCatch({
    pos <- as.integer(idx1)
    mp <- suppressWarnings(stats::glm(pos ~ x, family = stats::binomial(link = "probit")))
    unname(stats::coef(mp)[2L])
  }, error = function(e) NA_real_)

  list(
    b0 = b0_h, b1 = b1_h, sigma = sig_h,
    se_b0 = se_b0, se_b1 = se_b1, se_sigma = se_sig,
    escala_ape = escala_ape, ape_b1 = ape_b1, pea_b1 = pea_b1, ape_cond = ape_cond,
    razao_tobit = b1_h / sig_h, probit_g1 = probit_info,
    n_neg_mqo = sum(stats::fitted(mqo) < 0),
    log_lik = -opt$value,
    frac_zero = mean(idx0),
    mqo = mqo,
    mqo_pos = mqo_pos,
    convergiu = opt$convergence == 0L
  )
}

ajustar_censurada_dir <- function(x, w, cens) {
  idx_c <- cens == 1L
  idx_o <- !idx_c

  nll <- function(theta) {
    b0 <- theta[1L]; b1 <- theta[2L]; sig <- exp(theta[3L])
    xb <- b0 + b1 * x
    llc <- if (any(idx_c)) sum(stats::pnorm((w[idx_c] - xb[idx_c]) / sig, lower.tail = FALSE, log.p = TRUE)) else 0
    llo <- if (any(idx_o)) sum(stats::dnorm((w[idx_o] - xb[idx_o]) / sig, log = TRUE) - log(sig)) else 0
    -(llc + llo)
  }

  mqo_todos <- stats::lm(w ~ x)
  mqo_obs <- if (sum(idx_o) >= 3L) stats::lm(w[idx_o] ~ x[idx_o]) else NULL
  sig_ini <- max(stats::sigma(mqo_todos), 0.2)

  opt <- stats::optim(
    par = c(unname(stats::coef(mqo_todos)[1L]), unname(stats::coef(mqo_todos)[2L]), log(sig_ini)),
    fn = nll,
    method = "BFGS",
    hessian = TRUE,
    control = list(maxit = 500L, reltol = 1e-10)
  )
  res_h <- ep_de_hessiana(opt$hessian)
  sig_h <- unname(exp(opt$par[3L]))

  list(
    b0 = unname(opt$par[1L]), b1 = unname(opt$par[2L]), sigma = sig_h,
    se_b0 = res_h$ep[1L], se_b1 = res_h$ep[2L],
    se_sigma = if (is.finite(res_h$ep[3L])) sig_h * res_h$ep[3L] else NA_real_,
    log_lik = -opt$value,
    frac_cens = mean(idx_c),
    mqo_todos = mqo_todos,
    mqo_obs = mqo_obs,
    convergiu = opt$convergence == 0L
  )
}

ajustar_truncada_dir <- function(x, y, limite_c) {
  nll <- function(theta) {
    b0 <- theta[1L]; b1 <- theta[2L]; sig <- exp(theta[3L])
    xb <- b0 + b1 * x
    ll_num <- stats::dnorm((y - xb) / sig, log = TRUE) - log(sig)
    ll_den <- stats::pnorm((limite_c - xb) / sig, log.p = TRUE)
    -sum(ll_num - ll_den)
  }

  mqo <- stats::lm(y ~ x)
  sig_ini <- max(stats::sigma(mqo), 0.2)

  opt <- stats::optim(
    par = c(unname(stats::coef(mqo)[1L]), unname(stats::coef(mqo)[2L]), log(sig_ini)),
    fn = nll,
    method = "BFGS",
    hessian = TRUE,
    control = list(maxit = 500L, reltol = 1e-10)
  )
  res_h <- ep_de_hessiana(opt$hessian)
  sig_h <- unname(exp(opt$par[3L]))

  list(
    b0 = unname(opt$par[1L]), b1 = unname(opt$par[2L]), sigma = sig_h,
    se_b0 = res_h$ep[1L], se_b1 = res_h$ep[2L],
    se_sigma = if (is.finite(res_h$ep[3L])) sig_h * res_h$ep[3L] else NA_real_,
    log_lik = -opt$value,
    mqo = mqo,
    convergiu = opt$convergence == 0L
  )
}

predizer_tobit <- function(mod, x_grid) {
  xb <- mod$b0 + mod$b1 * x_grid
  c_val <- xb / mod$sigma
  lam <- razao_mills(c_val)
  data.frame(
    x = x_grid,
    y_star = xb,
    ey_pos = xb + mod$sigma * lam,
    ey_inc = stats::pnorm(c_val) * xb + mod$sigma * stats::dnorm(c_val)
  )
}

# Aba 4: Seleção amostral e Heckit em dois estágios

gerar_base_heckit <- function(n_max = 1200L, semente = NULL) {
  if (!is.null(semente)) {
    return(withr::with_seed(semente, gerar_base_heckit(n_max = n_max, semente = NULL)))
  }
  n_max <- as.integer(n_max)
  list(
    n_max = n_max,
    x = stats::rnorm(n_max, mean = 0, sd = 1),
    z_excl = stats::rnorm(n_max, mean = 0, sd = 1),
    e1 = stats::rnorm(n_max, mean = 0, sd = 1),
    e2 = stats::rnorm(n_max, mean = 0, sd = 1)
  )
}

construir_dados_heckit <- function(base, n = NULL, b0 = 2.0, b1 = 1.0,
                                   g0 = 0.2, g1 = 0.8, gz = 1.1, rho = 0.75) {
  n_ef <- if (is.null(n)) length(base$x) else min(as.integer(n), length(base$x))
  idx <- seq_len(n_ef)
  v <- base$e1[idx]
  u <- rho * base$e1[idx] + sqrt(max(0, 1 - rho^2)) * base$e2[idx]
  s_star <- g0 + g1 * base$x[idx] + gz * base$z_excl[idx] + v
  s <- as.integer(s_star >= 0)
  y_full <- b0 + b1 * base$x[idx] + u
  data.frame(
    x = base$x[idx],
    z_excl = base$z_excl[idx],
    s_star = s_star,
    s = s,
    y_full = y_full,
    y_obs = ifelse(s == 1L, y_full, NA_real_)
  )
}

# Heckit em 2 estágios com matriz de covariância assintótica corrigida de Heckman (1979)
ajustar_heckit <- function(df, usar_exclusao = TRUE) {
  mqo_full <- stats::lm(y_full ~ x, data = df)
  df1 <- df[df$s == 1L, , drop = FALSE]
  mqo_ing <- stats::lm(y_obs ~ x, data = df1)

  form_sel <- if (isTRUE(usar_exclusao)) s ~ x + z_excl else s ~ x
  probit_sel <- suppressWarnings(stats::glm(form_sel, data = df, family = stats::binomial(link = "probit")))
  wg_hat <- stats::predict(probit_sel, type = "link")
  lam_all <- razao_mills(wg_hat)

  idx1 <- df$s == 1L
  df1$lambda <- lam_all[idx1]
  wg1 <- wg_hat[idx1]

  ols2 <- stats::lm(y_obs ~ x + lambda, data = df1)
  b_hat <- stats::coef(ols2)
  ep_ols2_ing <- unname(stats::coef(summary(ols2))[, 2L])
  theta_lam <- unname(b_hat["lambda"])
  e2 <- stats::residuals(ols2)
  n1 <- nrow(df1)

  corr_x_lam <- stats::cor(df1$x, df1$lambda)

  delta_i <- df1$lambda * (df1$lambda + wg1)
  sigma2_u <- mean(e2^2) + (theta_lam^2) * mean(delta_i)
  sigma_u <- sqrt(max(sigma2_u, 1e-8))
  rho_raw <- theta_lam / sigma_u
  rho_hat <- max(min(rho_raw, 0.999), -0.999)

  X1 <- cbind(1, df1$x, df1$lambda)
  W1 <- stats::model.matrix(probit_sel)[idx1, , drop = FALSE]
  V_gamma <- stats::vcov(probit_sel)

  XtX_inv <- tryCatch(solve(crossprod(X1)), error = function(e) NULL)
  if (!is.null(XtX_inv) && is.finite(rho_hat)) {
    w_diag <- pmax(1 - (rho_hat^2) * delta_i, 1e-6)
    A_mat <- sigma2_u * crossprod(X1, X1 * w_diag)
    XtDW <- crossprod(X1, W1 * delta_i)
    Q_mat <- (theta_lam^2) * (XtDW %*% V_gamma %*% t(XtDW))
    V_2s <- XtX_inv %*% (A_mat + Q_mat) %*% XtX_inv
    ep_2s <- sqrt(pmax(diag(V_2s), 0))
  } else {
    ep_2s <- rep(NA_real_, 3L)
  }

  t_lam <- if (is.finite(ep_2s[3L]) && ep_2s[3L] > 0) theta_lam / ep_2s[3L] else NA_real_
  p_lam <- if (is.finite(t_lam)) 2 * stats::pnorm(-abs(t_lam)) else NA_real_

  list(
    mqo_full = mqo_full,
    mqo_ing = mqo_ing,
    probit_sel = probit_sel,
    ols2 = ols2,
    b0 = unname(b_hat[1L]),
    b1 = unname(b_hat[2L]),
    theta_lam = theta_lam,
    ep_2s = unname(ep_2s),
    ep_ols2_ing = ep_ols2_ing,
    t_lam = t_lam,
    p_lam = p_lam,
    sigma_u = sigma_u,
    rho_hat = rho_hat,
    corr_x_lam = corr_x_lam,
    frac_sel = mean(df$s),
    n_sel = n1,
    usar_exclusao = usar_exclusao,
    wg_all = wg_hat,
    lam_all = lam_all
  )
}
