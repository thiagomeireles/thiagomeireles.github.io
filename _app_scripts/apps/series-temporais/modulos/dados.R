# =============================================================================
# Script:  dados.R (cálculos puros e simulações de Séries temporais e autocorrelação)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-28
#
# Entrada:
#   - Parâmetros e escolhas fornecidos pelos módulos de interface
# Saída:
#   - Funções puras de tendência, sazonalidade, defasagens distribuídas finitas (FDL),
#     processos estacionários vs. passeio aleatório I(1), ACF/PACF, teste DF/ADF,
#     regressão espúria, correlação serial (DW, Breusch-Godfrey, Ljung-Box),
#     FGLS (Prais-Winsten e Cochrane-Orcutt), erros-padrão HAC (Newey-West),
#     cointegração (Engle-Granger e ECM), ARCH(1) e previsão fora da amostra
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

fmt_p_app <- function(p) {
  purrr::map_chr(p, \(val) {
    if (!is.finite(val)) return("—")
    if (val < 0.0001) tr("< 0,0001", "< 0.0001") else fmt_num(val, 4)
  })
}

gerar_base_ts <- function(n_max = 320L, ncol_z = 4L, semente = 2026L) {
  withr::with_seed(semente, {
    matrix(stats::rnorm(n_max * ncol_z), nrow = n_max, ncol = ncol_z)
  })
}

# Aba 1: Tendência, sazonalidade e FDL

simular_tendencia_sazonal <- function(n = 80L, tipo_tend = "linear", beta_t = 0.08,
                                      amp_saz = 1.5, efeito_x = 0.0, sigma = 0.9,
                                      base_z = NULL) {
  if (is.null(base_z)) base_z <- gerar_base_ts(max(n, 160L), 2L, 2041L)
  e_x <- base_z[seq_len(n), 1L]
  e_y <- base_z[seq_len(n), 2L]

  t_idx <- seq_len(n)
  trim <- ((t_idx - 1L) %% 4L) + 1L
  q2 <- as.numeric(trim == 2L)
  q3 <- as.numeric(trim == 3L)
  q4 <- as.numeric(trim == 4L)

  comp_tend <- if (tipo_tend == "quadratica") {
    beta_t * t_idx - 0.0006 * (t_idx - n / 2)^2 * sign(beta_t + 1e-8)
  } else if (tipo_tend == "exponencial") {
    exp(0.022 * sign(beta_t + 1e-8) * t_idx) - 1
  } else {
    beta_t * t_idx
  }

  pesos_trim <- c(-0.8, 0.3, 1.1, -0.6)
  comp_saz <- amp_saz * pesos_trim[trim]
  comp_irreg <- sigma * e_y

  x <- 10 + 0.07 * sign(beta_t + 1e-8) * t_idx + 0.6 * amp_saz * pesos_trim[trim] + 0.85 * e_x
  y <- 5 + comp_tend + comp_saz + efeito_x * (x - mean(x)) + comp_irreg

  data.frame(
    t = t_idx,
    trimestre = factor(trim, levels = 1:4, labels = paste0("T", 1:4)),
    q2 = q2,
    q3 = q3,
    q4 = q4,
    x = x,
    y = y,
    comp_tend = comp_tend,
    comp_saz = comp_saz,
    comp_irreg = comp_irreg
  )
}

ajustar_tendencia_sazonal <- function(df) {
  mod_ingenuo <- stats::lm(y ~ x, data = df)
  mod_tend <- stats::lm(y ~ x + t, data = df)
  mod_comp <- stats::lm(y ~ x + t + q2 + q3 + q4, data = df)

  # R² após remover tendência e sazonalidade de y (Wooldridge, eqs. 10.39-10.40)
  y_detrend <- stats::resid(stats::lm(y ~ t + q2 + q3 + q4, data = df))
  ssr_comp <- sum(stats::resid(mod_comp)^2)
  sst_detrend <- sum((y_detrend - mean(y_detrend))^2)
  r2_detrend <- max(0, 1 - ssr_comp / sst_detrend)

  # Teste F conjunto para dummies sazonais
  ssr_r <- sum(stats::resid(mod_tend)^2)
  gl_num <- 3L
  gl_den <- mod_comp$df.residual
  f_saz <- ((ssr_r - ssr_comp) / gl_num) / (ssr_comp / gl_den)
  p_saz <- stats::pf(f_saz, gl_num, gl_den, lower.tail = FALSE)

  extrair <- function(m, r2_liq = NA_real_) {
    s <- summary(m)$coefficients
    data.frame(
      beta_x = s["x", "Estimate"],
      ep_x = s["x", "Std. Error"],
      t_x = s["x", "t value"],
      p_x = s["x", "Pr(>|t|)"],
      r2 = summary(m)$r.squared,
      r2_adj = summary(m)$adj.r.squared,
      r2_detrend = r2_liq
    )
  }

  list(
    mod_ingenuo = mod_ingenuo,
    mod_tend = mod_tend,
    mod_comp = mod_comp,
    ingenuo = extrair(mod_ingenuo),
    tend = extrair(mod_tend),
    completo = extrair(mod_comp, r2_detrend),
    f_saz = f_saz,
    p_saz = p_saz,
    r2_detrend = r2_detrend
  )
}

simular_fdl <- function(n = 90L, q = 3L, delta0 = 0.8, rho_decai = 0.55,
                        rho_z = 0.70, sigma = 0.7, base_z = NULL) {
  n_total <- n + q + 10L
  if (is.null(base_z)) base_z <- gerar_base_ts(max(n_total, 160L), 2L, 2042L)
  ez <- base_z[seq_len(n_total), 1L]
  eu <- base_z[seq_len(n_total), 2L]

  z_raw <- as.numeric(stats::filter(ez, filter = rho_z, method = "recursive"))
  deltas_verd <- delta0 * (rho_decai ^ (0:q))

  idx <- (q + 1L):n_total
  mat_lags <- vapply(0:q, \(j) z_raw[idx - j], numeric(length(idx)))
  y_vec <- 2.0 + as.numeric(mat_lags %*% deltas_verd) + sigma * eu[idx]

  # Recorta exatamente n observações finais
  ini <- length(idx) - n + 1L
  fim <- length(idx)
  mat_obs <- mat_lags[ini:fim, , drop = FALSE]
  y_obs <- y_vec[ini:fim]

  df_fdl <- as.data.frame(mat_obs)
  names(df_fdl) <- paste0("z_", 0:q)
  df_fdl$y <- y_obs

  form_fdl <- stats::as.formula(paste("y ~", paste(paste0("z_", 0:q), collapse = " + ")))
  mod_fdl <- stats::lm(form_fdl, data = df_fdl)
  s_fdl <- summary(mod_fdl)$coefficients

  # Reparametrização para EP direto da LRP (Wooldridge, Exemplo 10.4)
  if (q >= 1L) {
    df_lrp <- data.frame(y = y_obs, z_0 = mat_obs[, 1L])
    diffs <- purrr::map(seq_len(q), \(j) mat_obs[, j + 1L] - mat_obs[, 1L])
    names(diffs) <- paste0("dz_", seq_len(q))
    df_lrp <- cbind(df_lrp, as.data.frame(diffs))
    form_lrp <- stats::as.formula(paste("y ~ z_0 +", paste(paste0("dz_", seq_len(q)), collapse = " + ")))
    mod_lrp <- stats::lm(form_lrp, data = df_lrp)
    s_lrp <- summary(mod_lrp)$coefficients["z_0", ]
  } else {
    s_lrp <- s_fdl["z_0", ]
  }

  deltas_est <- as.numeric(stats::coef(mod_fdl)[paste0("z_", 0:q)])
  ep_est <- as.numeric(s_fdl[paste0("z_", 0:q), "Std. Error"])

  df_def <- data.frame(
    lag = 0:q,
    delta_verd = deltas_verd,
    delta_est = deltas_est,
    ep_est = ep_est,
    cum_verd = cumsum(deltas_verd),
    cum_est = cumsum(deltas_est)
  )

  list(
    tabela_defasagens = df_def,
    impacto_est = deltas_est[1L],
    impacto_ep = ep_est[1L],
    impacto_verd = deltas_verd[1L],
    lrp_est = as.numeric(s_lrp[["Estimate"]]),
    lrp_ep = as.numeric(s_lrp[["Std. Error"]]),
    lrp_p = as.numeric(s_lrp[["Pr(>|t|)"]]),
    lrp_verd = sum(deltas_verd),
    r2 = summary(mod_fdl)$r.squared,
    n = n
  )
}

# Aba 2: Estacionariedade, passeio aleatório e regressão espúria

simular_processo_ts <- function(n = 120L, tipo = "ar1", param = 0.70,
                                drift = 0.12, sigma = 1.0, base_z = NULL) {
  if (is.null(base_z)) base_z <- gerar_base_ts(max(n + 1L, 200L), 1L, 2043L)
  e <- sigma * base_z[seq_len(n), 1L]

  y <- if (tipo == "ar1") {
    as.numeric(stats::filter(e, filter = param, method = "recursive"))
  } else if (tipo == "ma1") {
    e_ant <- c(0, e[-n])
    e + param * e_ant
  } else if (tipo == "rw") {
    cumsum(e)
  } else {
    cumsum(drift + e)
  }

  data.frame(t = seq_len(n), y = y)
}

calcular_acf_pacf <- function(y, lag_max = 16L) {
  n <- length(y)
  lag_max <- min(lag_max, n - 2L)
  acf_obj <- stats::acf(y, lag.max = lag_max, plot = FALSE)
  pacf_obj <- stats::pacf(y, lag.max = lag_max, plot = FALSE)

  vals_acf <- as.numeric(acf_obj$acf)[-1L]
  vals_pacf <- as.numeric(pacf_obj$acf)
  lags <- seq_along(vals_acf)

  t_idx <- seq_along(y)
  y_det <- stats::resid(stats::lm(y ~ t_idx))
  rho1_bruto <- stats::cor(y[-1L], y[-n])
  rho1_det <- stats::cor(y_det[-1L], y_det[-n])

  list(
    df = data.frame(
      lag = lags,
      acf = vals_acf,
      pacf = vals_pacf,
      ic = 1.96 / sqrt(n)
    ),
    rho1_bruto = rho1_bruto,
    rho1_det = rho1_det
  )
}

testar_adf <- function(y, lags = 1L, com_tendencia = FALSE) {
  n <- length(y)
  dy <- diff(y)
  y_lag <- y[-n]
  t_idx <- seq_len(n)[-1L]

  n_dy <- length(dy)
  idx <- (lags + 1L):n_dy

  df_adf <- data.frame(
    dy = dy[idx],
    y_lag = y_lag[idx],
    t = t_idx[idx]
  )

  termos <- "y_lag"
  if (com_tendencia) termos <- paste(termos, "+ t")

  if (lags > 0L) {
    mat_dy <- vapply(seq_len(lags), \(j) dy[idx - j], numeric(length(idx)))
    df_lags <- as.data.frame(mat_dy)
    names(df_lags) <- paste0("dy_l", seq_len(lags))
    df_adf <- cbind(df_adf, df_lags)
    termos <- paste(termos, "+", paste(names(df_lags), collapse = " + "))
  }

  mod <- stats::lm(stats::as.formula(paste("dy ~", termos)), data = df_adf)
  s <- summary(mod)$coefficients["y_lag", ]

  # Valores críticos de Wooldridge (Tabelas 18.2 e 18.3)
  crit <- if (com_tendencia) {
    c(`1%` = -3.96, `5%` = -3.41, `10%` = -3.12)
  } else {
    c(`1%` = -3.43, `5%` = -2.86, `10%` = -2.57)
  }

  list(
    theta_hat = as.numeric(s[["Estimate"]]),
    se_theta = as.numeric(s[["Std. Error"]]),
    t_stat = as.numeric(s[["t value"]]),
    criticos = crit,
    rejeita_5 = as.numeric(s[["t value"]]) < crit[["5%"]],
    lags = lags,
    com_tendencia = com_tendencia,
    n_eff = length(idx)
  )
}

simular_regressao_espuria <- function(n = 100L, n_rep = 200L, drift_y = 0.0,
                                      drift_x = 0.0, semente = 2044L) {
  withr::with_seed(semente, {
    ey <- matrix(stats::rnorm(n * n_rep), nrow = n, ncol = n_rep) + drift_y
    ex <- matrix(stats::rnorm(n * n_rep), nrow = n, ncol = n_rep) + drift_x
    Y <- purrr::map(seq_len(n_rep), \(j) cumsum(ey[, j])) |> do.call(what = cbind)
    X <- purrr::map(seq_len(n_rep), \(j) cumsum(ex[, j])) |> do.call(what = cbind)
  })

  calc_ols_col <- function(y_col, x_col) {
    xc <- x_col - mean(x_col)
    yc <- y_col - mean(y_col)
    sxx <- sum(xc^2)
    syy <- sum(yc^2)
    b1 <- sum(xc * yc) / sxx
    ssr <- sum((yc - b1 * xc)^2)
    se <- sqrt((ssr / (length(y_col) - 2L)) / sxx)
    t_val <- b1 / se
    r2 <- 1 - ssr / syy
    c(abs_t = abs(t_val), r2 = r2)
  }

  res_niv <- purrr::map(seq_len(n_rep), \(j) calc_ols_col(Y[, j], X[, j])) |>
    do.call(what = rbind)
  res_dif <- purrr::map(seq_len(n_rep), \(j) calc_ols_col(diff(Y[, j]), diff(X[, j]))) |>
    do.call(what = rbind)

  df_res <- data.frame(
    regime = rep(c("nivel", "diferenca"), each = n_rep),
    abs_t = c(res_niv[, "abs_t"], res_dif[, "abs_t"]),
    r2 = c(res_niv[, "r2"], res_dif[, "r2"])
  )

  list(
    df = df_res,
    taxa_rejeicao_nivel = mean(res_niv[, "abs_t"] > 1.96),
    taxa_rejeicao_dif = mean(res_dif[, "abs_t"] > 1.96),
    r2_mediano_nivel = stats::median(res_niv[, "r2"]),
    r2_mediano_dif = stats::median(res_dif[, "r2"]),
    y_ex = Y[, 1L],
    x_ex = X[, 1L]
  )
}

# Aba 3: Correlação serial, testes e correções

simular_ar1_erros <- function(n = 100L, beta0 = 1.0, beta1 = 1.5, rho_u = 0.70,
                              rho_x = 0.80, sigma_e = 1.0, incluir_ylag = FALSE,
                              base_z = NULL) {
  n_tot <- n + 1L
  if (is.null(base_z)) base_z <- gerar_base_ts(max(n_tot, 200L), 2L, 2045L)
  ex <- base_z[seq_len(n_tot), 1L]
  eu <- sigma_e * base_z[seq_len(n_tot), 2L]

  x <- as.numeric(stats::filter(ex, filter = rho_x, method = "recursive"))
  u <- as.numeric(stats::filter(eu, filter = rho_u, method = "recursive"))

  if (incluir_ylag) {
    # y_t = beta0 + 0.5 * y_{t-1} + beta1 * x_t + u_t
    y <- as.numeric(stats::filter(beta0 + beta1 * x + u, filter = 0.5, method = "recursive"))
    df <- data.frame(
      t = seq_len(n),
      y = y[-1L],
      y_lag = y[-n_tot],
      x = x[-1L],
      u = u[-1L]
    )
  } else {
    y <- beta0 + beta1 * x + u
    df <- data.frame(
      t = seq_len(n),
      y = y[-1L],
      x = x[-1L],
      u = u[-1L]
    )
  }
  df
}

diagnosticar_correlacao_serial <- function(mod, lag_bg = 3L) {
  u <- stats::resid(mod)
  n <- length(u)
  X <- stats::model.matrix(mod)

  # Durbin-Watson
  dw <- sum(diff(u)^2) / sum(u^2)

  # Teste t auxiliar simples (u_t ~ u_{t-1}) e com regressores gerais (eq. 12.18)
  mod_ar1_simp <- stats::lm(u[-1L] ~ u[-n] - 1)
  s_simp <- summary(mod_ar1_simp)$coefficients[1L, ]

  df_gen <- data.frame(u_t = u[-1L], u_lag = u[-n])
  X_sub <- X[-1L, -1L, drop = FALSE]
  if (ncol(X_sub) > 0L) {
    df_gen <- cbind(df_gen, as.data.frame(X_sub))
  }
  mod_ar1_gen <- stats::lm(u_t ~ ., data = df_gen)
  s_gen <- summary(mod_ar1_gen)$coefficients["u_lag", ]

  # Breusch-Godfrey AR(q) (Wooldridge, eqs. 12.22-12.24)
  q <- max(1L, as.integer(lag_bg))
  idx <- (q + 1L):n
  mat_ulags <- vapply(seq_len(q), \(j) u[idx - j], numeric(length(idx)))
  df_bg <- as.data.frame(mat_ulags)
  names(df_bg) <- paste0("u_l", seq_len(q))
  X_bg <- X[idx, -1L, drop = FALSE]
  if (ncol(X_bg) > 0L) df_bg <- cbind(as.data.frame(X_bg), df_bg)
  df_bg$u_t <- u[idx]

  mod_bg <- stats::lm(u_t ~ ., data = df_bg)
  r2_bg <- summary(mod_bg)$r.squared
  lm_bg <- length(idx) * r2_bg
  p_bg_lm <- stats::pchisq(lm_bg, df = q, lower.tail = FALSE)

  # Ljung-Box
  lb <- stats::Box.test(u, lag = q, type = "Ljung-Box")

  list(
    dw = dw,
    rho_simp = as.numeric(s_simp[["Estimate"]]),
    t_simp = as.numeric(s_simp[["t value"]]),
    p_simp = as.numeric(s_simp[["Pr(>|t|)"]]),
    rho_gen = as.numeric(s_gen[["Estimate"]]),
    t_gen = as.numeric(s_gen[["t value"]]),
    p_gen = as.numeric(s_gen[["Pr(>|t|)"]]),
    lm_bg = lm_bg,
    p_bg = p_bg_lm,
    q_bg = q,
    lb_stat = as.numeric(lb$statistic),
    lb_p = as.numeric(lb$p.value)
  )
}

estimar_newey_west <- function(mod, g = 4L) {
  X <- stats::model.matrix(mod)
  u <- stats::resid(mod)
  n <- nrow(X)
  k <- ncol(X)
  g <- max(0L, min(as.integer(g), n - 2L))

  Xu <- X * u
  omega <- crossprod(Xu)

  if (g >= 1L) {
    pesos <- 1 - seq_len(g) / (g + 1)
    termos <- purrr::map(seq_len(g), \(h) {
      A <- crossprod(Xu[(h + 1L):n, , drop = FALSE], Xu[1L:(n - h), , drop = FALSE])
      pesos[h] * (A + t(A))
    })
    omega <- omega + Reduce(`+`, termos)
  }

  bread <- solve(crossprod(X))
  vcov_hac <- (n / (n - k)) * (bread %*% omega %*% bread)
  coefs <- stats::coef(mod)
  ep_hac <- sqrt(diag(vcov_hac))
  t_hac <- coefs / ep_hac
  p_hac <- 2 * stats::pt(abs(t_hac), df = n - k, lower.tail = FALSE)

  data.frame(
    termo = names(coefs),
    estimativa = as.numeric(coefs),
    ep = as.numeric(ep_hac),
    t_val = as.numeric(t_hac),
    p_val = as.numeric(p_hac)
  )
}

estimar_fgls_ar1 <- function(y, X, metodo = c("pw", "co"), max_iter = 20L, tol = 1e-6) {
  metodo <- match.arg(metodo)
  n <- length(y)
  mod_init <- stats::lm.fit(X, y)
  u <- mod_init$residuals
  rho <- sum(u[-1L] * u[-n]) / sum(u[-n]^2)

  passo_fgls <- function(rho_cur) {
    rho_c <- max(-0.99, min(0.99, rho_cur))
    y_q <- y[-1L] - rho_c * y[-n]
    X_q <- X[-1L, , drop = FALSE] - rho_c * X[-n, , drop = FALSE]

    if (metodo == "pw") {
      fator <- sqrt(1 - rho_c^2)
      y_t <- c(fator * y[1L], y_q)
      X_t <- rbind(fator * X[1L, , drop = FALSE], X_q)
    } else {
      y_t <- y_q
      X_t <- X_q
    }

    ajuste <- stats::lm.fit(X_t, y_t)
    u_novo <- as.numeric(y - X %*% ajuste$coefficients)
    rho_novo <- sum(u_novo[-1L] * u_novo[-n]) / sum(u_novo[-n]^2)
    list(ajuste = ajuste, y_t = y_t, X_t = X_t, rho = rho_novo)
  }

  estado <- purrr::reduce(seq_len(max_iter), \(acc, iter) {
    if (!is.null(acc$parou) && acc$parou) return(acc)
    res <- passo_fgls(acc$rho)
    parou <- abs(res$rho - acc$rho) < tol
    c(res, list(parou = parou))
  }, .init = list(rho = rho, parou = FALSE))

  X_t <- estado$X_t
  y_t <- estado$y_t
  b <- estado$ajuste$coefficients
  res_t <- estado$ajuste$residuals
  gl <- nrow(X_t) - ncol(X_t)
  s2 <- sum(res_t^2) / gl
  ep <- sqrt(diag(s2 * solve(crossprod(X_t))))
  t_val <- b / ep
  p_val <- 2 * stats::pt(abs(t_val), df = gl, lower.tail = FALSE)

  list(
    rho = estado$rho,
    tabela = data.frame(
      termo = colnames(X),
      estimativa = as.numeric(b),
      ep = as.numeric(ep),
      t_val = as.numeric(t_val),
      p_val = as.numeric(p_val)
    )
  )
}

# Aba 4: Para ir além — Cointegração/ECM, ARCH(1) e Previsão fora da amostra

simular_cointegracao_ecm <- function(n = 120L, cointegrada = TRUE, beta = 1.2,
                                     delta_ecm = -0.35, sigma = 0.7, base_z = NULL) {
  if (is.null(base_z)) base_z <- gerar_base_ts(max(n, 200L), 2L, 2046L)
  ex <- 0.8 * base_z[seq_len(n), 1L]
  ey <- sigma * base_z[seq_len(n), 2L]

  x <- cumsum(ex)

  if (cointegrada) {
    # Equilíbrio de longo prazo: y_t = 2 + beta * x_t + s_t, com s_t estacionário AR(1)
    rho_s <- 1 + delta_ecm
    s <- as.numeric(stats::filter(ey, filter = rho_s, method = "recursive"))
    y <- 2.0 + beta * x + s
  } else {
    y <- 2.0 + cumsum(ey)
  }

  # Passo 1 Engle-Granger
  mod_eg <- stats::lm(y ~ x)
  u_hat <- stats::resid(mod_eg)
  adf_eg <- testar_adf(u_hat, lags = 1L, com_tendencia = FALSE)

  # Valores críticos Engle-Granger (Wooldridge, Tabela 18.4, sem tendência)
  crit_eg <- c(`1%` = -3.90, `5%` = -3.34, `10%` = -3.04)
  rejeita_eg <- adf_eg$t_stat < crit_eg[["5%"]]

  # Passo 2 ECM: dy_t ~ dx_t + u_hat_{t-1}
  dy <- diff(y)
  dx <- diff(x)
  u_lag <- u_hat[-n]
  mod_ecm <- stats::lm(dy ~ dx + u_lag)
  s_ecm <- summary(mod_ecm)$coefficients

  list(
    df = data.frame(t = seq_len(n), x = x, y = y, u_hat = u_hat),
    beta_eg = as.numeric(stats::coef(mod_eg)[["x"]]),
    r2_eg = summary(mod_eg)$r.squared,
    t_eg = adf_eg$t_stat,
    crit_eg = crit_eg,
    rejeita_eg = rejeita_eg,
    delta_ecm_est = as.numeric(s_ecm["u_lag", "Estimate"]),
    delta_ecm_ep = as.numeric(s_ecm["u_lag", "Std. Error"]),
    delta_ecm_p = as.numeric(s_ecm["u_lag", "Pr(>|t|)"]),
    gamma_dx_est = as.numeric(s_ecm["dx", "Estimate"])
  )
}

simular_arch1 <- function(n = 200L, alpha0 = 0.25, alpha1 = 0.75, base_z = NULL) {
  if (is.null(base_z)) base_z <- gerar_base_ts(max(n, 240L), 1L, 2047L)
  z <- base_z[seq_len(n), 1L]

  u <- purrr::accumulate(
    z[-1L],
    \(u_prev, z_t) sqrt(alpha0 + alpha1 * u_prev^2) * z_t,
    .init = sqrt(alpha0) * z[1L]
  )

  u2 <- u^2
  mod_arch <- stats::lm(u2[-1L] ~ u2[-n])
  s_arch <- summary(mod_arch)$coefficients["u2[-n]", ]

  acf_u <- calcular_acf_pacf(u, lag_max = 12L)$df
  acf_u2 <- calcular_acf_pacf(u2, lag_max = 12L)$df

  df_acf <- data.frame(
    lag = acf_u$lag,
    acf_u = acf_u$acf,
    acf_u2 = acf_u2$acf,
    ic = acf_u$ic
  )

  list(
    df = data.frame(t = seq_len(n), u = u, u2 = u2),
    df_acf = df_acf,
    alpha1_est = as.numeric(s_arch[["Estimate"]]),
    ep_alpha1 = as.numeric(s_arch[["Std. Error"]]),
    t_alpha1 = as.numeric(s_arch[["t value"]]),
    p_alpha1 = as.numeric(s_arch[["Pr(>|t|)"]])
  )
}

simular_previsao_oos <- function(n_treino = 80L, h = 12L, rho = 0.75,
                                 amp_saz = 1.2, sigma = 0.9, base_z = NULL) {
  n_tot <- n_treino + h
  if (is.null(base_z)) base_z <- gerar_base_ts(max(n_tot, 160L), 1L, 2048L)
  e <- sigma * base_z[seq_len(n_tot), 1L]

  t_idx <- seq_len(n_tot)
  trim <- ((t_idx - 1L) %% 4L) + 1L
  pesos_trim <- c(-0.9, 0.4, 1.0, -0.5)
  ar_comp <- as.numeric(stats::filter(e, filter = rho, method = "recursive"))
  y <- 10 + 0.06 * t_idx + amp_saz * pesos_trim[trim] + ar_comp

  df_all <- data.frame(
    t = t_idx,
    q2 = as.numeric(trim == 2L),
    q3 = as.numeric(trim == 3L),
    q4 = as.numeric(trim == 4L),
    y = y
  )

  df_tr <- df_all[seq_len(n_treino), ]
  df_te <- df_all[(n_treino + 1L):n_tot, ]

  # 1) Média simples
  prev_mean <- rep(mean(df_tr$y), h)

  # 2) Tendência + Sazonalidade (TSLM)
  mod_tslm <- stats::lm(y ~ t + q2 + q3 + q4, data = df_tr)
  prev_tslm <- as.numeric(stats::predict(mod_tslm, newdata = df_te))

  # 3) Tendência + Sazonalidade + AR(1) nos resíduos (recursivo)
  res_tr <- stats::resid(mod_tslm)
  rho_hat <- sum(res_tr[-1L] * res_tr[-n_treino]) / sum(res_tr[-n_treino]^2)
  rho_hat <- max(-0.95, min(0.95, rho_hat))
  e_ar <- res_tr[-1L] - rho_hat * res_tr[-n_treino]
  s2_ar <- sum(e_ar^2) / (n_treino - 6L)

  horizontes <- seq_len(h)
  prev_ar <- prev_tslm + (rho_hat ^ horizontes) * res_tr[n_treino]
  # Variância acumulada do erro de previsão de AR(1) a h passos: sigma^2 * sum_{j=0}^{h-1} rho^{2j}
  var_h <- vapply(horizontes, \(hh) s2_ar * sum((rho_hat ^ (0:(hh - 1L)))^2), numeric(1L))
  ic_inf <- prev_ar - 1.96 * sqrt(var_h)
  ic_sup <- prev_ar + 1.96 * sqrt(var_h)

  metricas <- function(obs, prev) {
    err <- obs - prev
    c(rmse = sqrt(mean(err^2)), mae = mean(abs(err)))
  }

  m_mean <- metricas(df_te$y, prev_mean)
  m_tslm <- metricas(df_te$y, prev_tslm)
  m_ar <- metricas(df_te$y, prev_ar)

  list(
    treino = df_tr,
    teste = data.frame(
      t = df_te$t,
      y_obs = df_te$y,
      prev_mean = prev_mean,
      prev_tslm = prev_tslm,
      prev_ar = prev_ar,
      ic_inf = ic_inf,
      ic_sup = ic_sup
    ),
    metricas = data.frame(
      modelo = c("mean", "tslm", "ar_tslm"),
      rmse = c(m_mean[["rmse"]], m_tslm[["rmse"]], m_ar[["rmse"]]),
      mae = c(m_mean[["mae"]], m_tslm[["mae"]], m_ar[["mae"]])
    ),
    rho_hat = rho_hat
  )
}
