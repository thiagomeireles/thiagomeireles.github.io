# =============================================================================
# Script:  dados.R (cálculos puros e simulações de Séries temporais e autocorrelação)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-28
#
# Entrada:
#   - Parâmetros e escolhas fornecidos pelos módulos de interface
# Saída:
#   - Funções puras de tendência (linear, quadrática e exponencial em log),
#     sazonalidade e R² líquido (Wooldridge eqs. 10.24–10.41), defasagens
#     distribuídas finitas (FDL) com reparametrização da LRP (Ex. 10.4),
#     processos I(0), estacionários em tendência e I(1) (ACF/PACF, ρ̂₁ bruto vs.
#     sem tendência e teste DF/ADF, Caps. 11 e 18), regressão espúria matricial,
#     correlação serial sob exogeneidade estrita, retroalimentação e y_{t-1}
#     (DW, Durbin geral, Breusch-Godfrey, Ljung-Box, Prais-Winsten,
#     Cochrane-Orcutt, Newey-West HAC e ARDL completo, Cap. 12), cointegração
#     (Engle-Granger, DOLS e ECM), ARCH(1) e previsão fora da amostra
#     (recursiva vs. direta, RMSE e MAE; Wooldridge Cap. 18 e Yuksel & Aydede Caps. 28–29)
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

fmt_p_app <- function(p) {
  purrr::map_chr(p, \(val) {
    if (!is.finite(val)) return("—")
    if (val < 0.0001) tr("< 0,0001", "< 0.0001") else fmt_num(val, 4)
  })
}

# Renderiza dois gráficos ggplot2 lado a lado sem fresta branca no modo escuro
# e com margem/título calibrados para meia largura
desenhar_paineis_grid <- function(p1, p2, pal) {
  ajustar <- function(p, margem_dir = 12) {
    p + ggplot2::theme(
      plot.title = ggplot2::element_text(size = 13.5, face = "bold", hjust = 0),
      plot.subtitle = ggplot2::element_text(size = 11, hjust = 0, colour = pal$secundario),
      plot.margin = ggplot2::margin(8, margem_dir, 8, 8)
    )
  }
  grid::grid.newpage()
  grid::grid.rect(gp = grid::gpar(fill = pal$fundo, col = NA))
  grid::pushViewport(grid::viewport(layout = grid::grid.layout(1L, 2L)))
  print(ajustar(p1, 12), vp = grid::viewport(layout.pos.row = 1L, layout.pos.col = 1L))
  print(ajustar(p2, 14), vp = grid::viewport(layout.pos.row = 1L, layout.pos.col = 2L))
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
  if (is.null(base_z)) base_z <- gerar_base_ts(max(n, 200L), 2L, 2041L)
  e_x <- base_z[seq_len(n), 1L]
  e_y <- base_z[seq_len(n), 2L]

  t_idx <- seq_len(n)
  t2_idx <- t_idx^2
  trim <- ((t_idx - 1L) %% 4L) + 1L
  q2 <- as.numeric(trim == 2L)
  q3 <- as.numeric(trim == 3L)
  q4 <- as.numeric(trim == 4L)

  pesos_trim <- c(-0.8, 0.3, 1.1, -0.6)
  sinal_t <- if (beta_t >= 0) 1 else -1

  # DGP invariante a n (mudar n apenas estende t = 1..n, sem alterar observações passadas)
  if (tipo_tend == "quadratica") {
    curv_x <- 0.0009 * sinal_t * (t_idx - 45)^2
    curv_y <- 0.0014 * sinal_t * (t_idx - 45)^2
    x <- 10 + 0.05 * sinal_t * t_idx + curv_x + 0.6 * amp_saz * pesos_trim[trim] + 0.85 * e_x
    comp_tend <- beta_t * t_idx + curv_y
    comp_saz <- amp_saz * pesos_trim[trim]
    comp_irreg <- sigma * e_y
    y <- 5 + comp_tend + comp_saz + efeito_x * (x - 10) + comp_irreg
  } else if (tipo_tend == "exponencial") {
    taxa_g <- 0.16 * beta_t
    x <- 10 + 0.06 * sinal_t * t_idx + 0.5 * amp_saz * pesos_trim[trim] + 0.75 * e_x
    comp_tend <- taxa_g * t_idx
    comp_saz <- 0.12 * amp_saz * pesos_trim[trim]
    comp_irreg <- 0.12 * sigma * e_y
    log_y <- 1.8 + comp_tend + comp_saz + efeito_x * (x - 10) + comp_irreg
    y <- exp(log_y)
  } else {
    x <- 10 + 0.07 * sinal_t * t_idx + 0.6 * amp_saz * pesos_trim[trim] + 0.85 * e_x
    comp_tend <- beta_t * t_idx
    comp_saz <- amp_saz * pesos_trim[trim]
    comp_irreg <- sigma * e_y
    y <- 5 + comp_tend + comp_saz + efeito_x * (x - 10) + comp_irreg
  }

  data.frame(
    t = t_idx,
    t2 = t2_idx,
    trimestre = factor(trim, levels = 1:4, labels = paste0("T", 1:4)),
    q2 = q2,
    q3 = q3,
    q4 = q4,
    x = x,
    y = y,
    log_y = if (tipo_tend == "exponencial") log(y) else NA_real_,
    tipo_tend = tipo_tend,
    comp_tend = comp_tend,
    comp_saz = comp_saz,
    comp_irreg = comp_irreg
  )
}

ajustar_tendencia_sazonal <- function(df, tipo_tend = NULL) {
  if (is.null(tipo_tend)) {
    tipo_tend <- if ("tipo_tend" %in% names(df)) df$tipo_tend[1L] else "linear"
  }

  # Na tendência exponencial os três modelos usam log(Y), para que β̂ₓ seja sempre
  # a mesma semielasticidade e as linhas da tabela sejam comparáveis (eq. 10.26)
  if (tipo_tend == "exponencial") df$y <- log(df$y)

  mod_ingenuo <- stats::lm(y ~ x, data = df)
  mod_tend <- stats::lm(y ~ x + t, data = df)

  # R² líquido de tendência linear para o Modelo 2 (Wooldridge, eqs. 10.39–10.40)
  y_det_lin <- stats::resid(stats::lm(y ~ t, data = df))
  r2_det_tend <- max(0, 1 - sum(stats::resid(mod_tend)^2) / sum(y_det_lin^2))

  # Modelo 3 respeita a forma funcional da tendência (linear, quadrática t + t², ou log(Y) exponencial)
  if (tipo_tend == "quadratica") {
    mod_base_saz <- stats::lm(y ~ x + t + t2, data = df)
    mod_comp <- stats::lm(y ~ x + t + t2 + q2 + q3 + q4, data = df)
    y_det_comp <- stats::resid(stats::lm(y ~ t + t2 + q2 + q3 + q4, data = df))
  } else {
    mod_base_saz <- mod_tend
    mod_comp <- stats::lm(y ~ x + t + q2 + q3 + q4, data = df)
    y_det_comp <- stats::resid(stats::lm(y ~ t + q2 + q3 + q4, data = df))
  }

  ssr_comp <- sum(stats::resid(mod_comp)^2)
  r2_detrend <- max(0, 1 - ssr_comp / sum(y_det_comp^2))

  # Teste F conjunto para as 3 dummies sazonais no Modelo 3
  ssr_r <- sum(stats::resid(mod_base_saz)^2)
  gl_num <- 3L
  gl_den <- mod_comp$df.residual
  f_saz <- ((ssr_r - ssr_comp) / gl_num) / (ssr_comp / gl_den)
  p_saz <- stats::pf(f_saz, gl_num, gl_den, lower.tail = FALSE)

  extrair <- function(m, r2_liq = NA_real_) {
    s <- summary(m)$coefficients
    data.frame(
      beta_x = limpar_zero(s["x", "Estimate"]),
      ep_x = s["x", "Std. Error"],
      t_x = limpar_zero(s["x", "t value"]),
      p_x = s["x", "Pr(>|t|)"],
      r2 = summary(m)$r.squared,
      r2_adj = summary(m)$adj.r.squared,
      r2_detrend = r2_liq
    )
  }

  list(
    tipo_tend = tipo_tend,
    mod_ingenuo = mod_ingenuo,
    mod_tend = mod_tend,
    mod_comp = mod_comp,
    ingenuo = extrair(mod_ingenuo),
    tend = extrair(mod_tend, r2_det_tend),
    completo = extrair(mod_comp, r2_detrend),
    f_saz = f_saz,
    p_saz = p_saz,
    r2_det_tend = r2_det_tend,
    r2_detrend = r2_detrend
  )
}

simular_fdl <- function(n = 90L, q = 3L, delta0 = 0.8, rho_decai = 0.55,
                        rho_z = 0.70, sigma = 0.7, base_z = NULL) {
  burn <- 20L
  n_total <- burn + n
  if (is.null(base_z)) base_z <- gerar_base_ts(max(n_total, 200L), 2L, 2042L)
  ez <- base_z[seq_len(n_total), 1L]
  eu <- base_z[seq_len(n_total), 2L]

  z_raw <- as.numeric(stats::filter(ez, filter = rho_z, method = "recursive"))
  deltas_verd <- delta0 * (rho_decai ^ (0:q))

  # Convenção de Wooldridge (seção 10.2, p. 349): amostra observada fixa t = 1..n,
  # usando valores pré-amostrais do burn-in para as defasagens iniciais
  idx <- (burn + 1L):(burn + n)
  cols_lags <- purrr::map(0:q, \(j) z_raw[idx - j])
  names(cols_lags) <- paste0("z_", 0:q)
  df_fdl <- as.data.frame(cols_lags)
  mat_obs <- as.matrix(df_fdl)

  y_obs <- 2.0 + as.numeric(mat_obs %*% deltas_verd) + sigma * eu[idx]
  df_fdl$y <- y_obs

  form_fdl <- stats::as.formula(paste("y ~", paste(paste0("z_", 0:q), collapse = " + ")))
  mod_fdl <- stats::lm(form_fdl, data = df_fdl)
  sum_fdl <- summary(mod_fdl)
  s_fdl <- sum_fdl$coefficients

  # Reparametrização para EP direto da LRP (Wooldridge, Exemplo 10.4, pp. 358–359)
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
  gl_res <- mod_fdl$df.residual
  t_crit <- stats::qt(0.975, df = gl_res)

  f_stat <- as.numeric(sum_fdl$fstatistic[["value"]])
  p_conj <- stats::pf(f_stat, q + 1L, gl_res, lower.tail = FALSE)

  df_def <- data.frame(
    lag = 0:q,
    delta_verd = deltas_verd,
    delta_est = deltas_est,
    ep_est = ep_est,
    ic_inf = deltas_est - t_crit * ep_est,
    ic_sup = deltas_est + t_crit * ep_est,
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
    f_conj = f_stat,
    p_conj = p_conj,
    t_crit = t_crit,
    r2 = sum_fdl$r.squared,
    n = n
  )
}

# Aba 2: Estacionariedade, passeio aleatório e regressão espúria

simular_processo_ts <- function(n = 120L, tipo = "ar1", param = 0.70,
                                drift = 0.12, sigma = 1.0, base_z = NULL) {
  burn <- 20L
  n_tot <- burn + n
  if (is.null(base_z)) base_z <- gerar_base_ts(max(n_tot, 240L), 1L, 2043L)
  e_all <- sigma * base_z[seq_len(n_tot), 1L]
  e <- e_all[(burn + 1L):n_tot]
  t_idx <- seq_len(n)

  y <- if (tipo == "ar1") {
    ar_all <- as.numeric(stats::filter(e_all, filter = param, method = "recursive"))
    ar_all[(burn + 1L):n_tot]
  } else if (tipo == "ma1") {
    e_ant <- e_all[burn:(n_tot - 1L)]
    e + param * e_ant
  } else if (tipo == "trend_stat") {
    # Processo estacionário em tendência (Wooldridge, seção 11.1, p. 384):
    # tendência determinística + componente AR(1) fracamente dependente
    ar_all <- as.numeric(stats::filter(e_all, filter = param, method = "recursive"))
    drift * t_idx + ar_all[(burn + 1L):n_tot]
  } else if (tipo == "rw") {
    cumsum(e)
  } else {
    cumsum(drift + e)
  }

  data.frame(t = t_idx, y = y)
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
  lags <- max(0L, as.integer(lags))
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
    cols_dy <- purrr::map(seq_len(lags), \(j) dy[idx - j])
    names(cols_dy) <- paste0("dy_l", seq_len(lags))
    df_adf <- cbind(df_adf, as.data.frame(cols_dy))
    termos <- paste(termos, "+", paste(names(cols_dy), collapse = " + "))
  }

  mod <- stats::lm(stats::as.formula(paste("dy ~", termos)), data = df_adf)
  s <- summary(mod)$coefficients["y_lag", ]

  # Valores críticos assintóticos de Wooldridge (Tabelas 18.2 e 18.3, pp. 640 e 643)
  crit <- if (com_tendencia) {
    c(`1%` = -3.96, `2.5%` = -3.66, `5%` = -3.41, `10%` = -3.12)
  } else {
    c(`1%` = -3.43, `2.5%` = -3.12, `5%` = -2.86, `10%` = -2.57)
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

gerar_base_espuria <- function(n_max = 220L, n_rep = 400L, semente = 2044L) {
  withr::with_seed(semente, {
    list(
      ey = matrix(stats::rnorm(n_max * n_rep), nrow = n_max, ncol = n_rep),
      ex = matrix(stats::rnorm(n_max * n_rep), nrow = n_max, ncol = n_rep)
    )
  })
}

simular_regressao_espuria <- function(n = 100L, n_rep = 400L, drift_y = 0.0,
                                      drift_x = 0.0, incluir_tend = FALSE,
                                      semente = 2044L, base_esp = NULL) {
  if (is.null(base_esp)) base_esp <- gerar_base_espuria(max(n, 220L), n_rep, semente)
  n_rep_eff <- min(n_rep, ncol(base_esp$ey))
  ey <- base_esp$ey[seq_len(n), seq_len(n_rep_eff), drop = FALSE] + drift_y
  ex <- base_esp$ex[seq_len(n), seq_len(n_rep_eff), drop = FALSE] + drift_x

  # Soma acumulada matricial por coluna (sem laço for/apply): L %*% E
  L_cum <- lower.tri(diag(n), diag = TRUE)
  storage.mode(L_cum) <- "double"
  Y <- L_cum %*% ey
  X <- L_cum %*% ex

  # MQO vetorizado em M colunas simultaneamente (com ou sem partialling-out de t, FWL)
  ols_matricial <- function(Y_mat, X_mat, detrend_t = FALSE) {
    nr <- nrow(Y_mat)
    syy_tot <- colSums( sweep(Y_mat, 2L, colMeans(Y_mat), `-`)^2 )
    if (detrend_t) {
      tc <- seq_len(nr) - (nr + 1) / 2
      stt <- sum(tc^2)
      Yc_mean <- sweep(Y_mat, 2L, colMeans(Y_mat), `-`)
      Xc_mean <- sweep(X_mat, 2L, colMeans(X_mat), `-`)
      bt_y <- as.numeric(crossprod(tc, Yc_mean)) / stt
      bt_x <- as.numeric(crossprod(tc, Xc_mean)) / stt
      Yc <- Yc_mean - tcrossprod(tc, bt_y)
      Xc <- Xc_mean - tcrossprod(tc, bt_x)
      gl <- nr - 3L
    } else {
      Yc <- sweep(Y_mat, 2L, colMeans(Y_mat), `-`)
      Xc <- sweep(X_mat, 2L, colMeans(X_mat), `-`)
      gl <- nr - 2L
    }
    sxx <- colSums(Xc^2)
    b1 <- colSums(Xc * Yc) / sxx
    res <- Yc - sweep(Xc, 2L, b1, `*`)
    ssr <- colSums(res^2)
    se <- sqrt((ssr / gl) / sxx)
    abs_t <- abs(b1 / se)
    r2 <- pmax(0, 1 - ssr / syy_tot)
    list(abs_t = abs_t, r2 = r2, t_crit = stats::qt(0.975, df = gl))
  }

  res_niv <- ols_matricial(Y, X, detrend_t = incluir_tend)
  dY <- Y[-1L, , drop = FALSE] - Y[-n, , drop = FALSE]
  dX <- X[-1L, , drop = FALSE] - X[-n, , drop = FALSE]
  res_dif <- ols_matricial(dY, dX, detrend_t = FALSE)

  df_res <- data.frame(
    regime = rep(c("nivel", "diferenca"), each = n_rep_eff),
    abs_t = c(res_niv$abs_t, res_dif$abs_t),
    r2 = c(res_niv$r2, res_dif$r2)
  )

  list(
    df = df_res,
    n_rep = n_rep_eff,
    t_crit_nivel = res_niv$t_crit,
    t_crit_dif = res_dif$t_crit,
    taxa_rejeicao_nivel = mean(res_niv$abs_t > res_niv$t_crit),
    taxa_rejeicao_dif = mean(res_dif$abs_t > res_dif$t_crit),
    r2_mediano_nivel = stats::median(res_niv$r2),
    r2_mediano_dif = stats::median(res_dif$r2),
    y_ex = Y[, 1L],
    x_ex = X[, 1L]
  )
}

# Aba 3: Correlação serial, regimes de exogeneidade, testes e correções

simular_ar1_erros <- function(n = 100L, beta0 = 1.0, beta1 = 1.5, rho_u = 0.70,
                              rho_x = 0.80, sigma_e = 1.0, incluir_ylag = FALSE,
                              regime = NULL, base_z = NULL) {
  if (is.null(regime)) {
    regime <- if (isTRUE(incluir_ylag)) "ylag_ar1" else "estrita"
  }
  burn <- 20L
  n_tot <- burn + n
  if (is.null(base_z)) base_z <- gerar_base_ts(max(n_tot, 240L), 2L, 2045L)
  ex_raw <- base_z[seq_len(n_tot), 1L]
  eu_raw <- sigma_e * base_z[seq_len(n_tot), 2L]

  z_exo <- as.numeric(stats::filter(ex_raw, filter = rho_x, method = "recursive"))
  idx <- (burn + 1L):n_tot

  if (regime == "feedback") {
    # Viola exogeneidade estrita (Wooldridge, eq. 12.35: Cov(x_{t+1}, u_t) != 0)
    # mantendo exogeneidade contemporânea TS.3' (E(u_t | x_t) = 0, eq. 12.34):
    # u_t = e_t + theta * e_{t-1} (MA(1)) e x_t reage causalmente ao choque passado e_{t-2}.
    # Assim, x_t depende apenas de (z_t, e_{t-2}), independente de u_t = e_t + theta*e_{t-1}
    # -> OLS é consistente para beta1 = 1,50 (e Newey-West HAC é válido),
    # mas x_{t+1} contém e_{t-1}, correlacionando-se com u_t e enviando FGLS (PW/CO) para longe!
    u_all <- eu_raw + rho_u * c(0, eu_raw[-n_tot])
    e_lag2 <- c(0, 0, eu_raw[seq_len(n_tot - 2L)])
    x_all <- 0.75 * z_exo - 1.35 * sign(rho_u + 1e-8) * e_lag2
    y_all <- beta0 + beta1 * x_all + u_all
    data.frame(
      t = seq_len(n),
      y = y_all[idx],
      x = x_all[idx],
      x_lag = x_all[idx - 1L],
      u = u_all[idx],
      regime = regime
    )
  } else if (regime == "ylag_ar1") {
    # Modelo dinâmico com y_{t-1} e erro AR(1) (Wooldridge, seção 12.1, eqs. 12.8–12.9):
    # Cov(y_{t-1}, u_t) = rho * Cov(y_{t-1}, u_{t-1}) != 0 torna o próprio OLS de y ~ y_lag + x
    # inconsistente por dinâmica incompleta; a forma dinamicamente completa (eq. 12.9) inclui y_{t-2} e x_{t-1}.
    u_all <- as.numeric(stats::filter(eu_raw, filter = rho_u, method = "recursive"))
    y_all <- as.numeric(stats::filter(beta0 + beta1 * z_exo + u_all, filter = 0.5, method = "recursive"))
    data.frame(
      t = seq_len(n),
      y = y_all[idx],
      y_lag = y_all[idx - 1L],
      y_lag2 = y_all[idx - 2L],
      x = z_exo[idx],
      x_lag = z_exo[idx - 1L],
      u = u_all[idx],
      regime = regime
    )
  } else {
    # Exogeneidade estrita TS.1–TS.4 com erro AR(1) (Wooldridge, seções 12.1 e 12.3):
    # OLS e FGLS são consistentes; EP convencional do OLS subestima Var(beta_1) quando rho > 0 e rho_x > 0 (eq. 12.4);
    # Prais-Winsten e Cochrane-Orcutt ganham eficiência assintótica.
    u_all <- as.numeric(stats::filter(eu_raw, filter = rho_u, method = "recursive"))
    y_all <- beta0 + beta1 * z_exo + u_all
    data.frame(
      t = seq_len(n),
      y = y_all[idx],
      x = z_exo[idx],
      x_lag = z_exo[idx - 1L],
      u = u_all[idx],
      regime = regime
    )
  }
}

diagnosticar_correlacao_serial <- function(mod, lag_bg = 3L) {
  u <- stats::resid(mod)
  n <- length(u)
  X <- stats::model.matrix(mod)

  # Durbin-Watson (Wooldridge, eq. 12.15)
  dw <- sum(diff(u)^2) / sum(u^2)

  # Teste t auxiliar simples (eq. 12.14, exige exog. estrita) e geral de Durbin (eq. 12.18)
  mod_ar1_simp <- stats::lm(u[-1L] ~ u[-n] - 1)
  s_simp <- summary(mod_ar1_simp)$coefficients[1L, ]

  df_gen <- data.frame(u_t = u[-1L], u_lag = u[-n])
  X_sub <- X[-1L, -1L, drop = FALSE]
  if (ncol(X_sub) > 0L) {
    df_gen <- cbind(df_gen, as.data.frame(X_sub))
  }
  mod_ar1_gen <- stats::lm(u_t ~ ., data = df_gen)
  s_gen <- summary(mod_ar1_gen)$coefficients["u_lag", ]

  # Breusch-Godfrey AR(q): LM = (n - q) * R²_u e versão F (Wooldridge, eqs. 12.22–12.24)
  q <- max(1L, as.integer(lag_bg))
  idx <- (q + 1L):n
  cols_ulags <- purrr::map(seq_len(q), \(j) u[idx - j])
  names(cols_ulags) <- paste0("u_l", seq_len(q))
  df_bg <- as.data.frame(cols_ulags)
  X_bg <- X[idx, -1L, drop = FALSE]
  if (ncol(X_bg) > 0L) df_bg <- cbind(as.data.frame(X_bg), df_bg)
  df_bg$u_t <- u[idx]

  mod_bg <- stats::lm(u_t ~ ., data = df_bg)
  r2_bg <- summary(mod_bg)$r.squared
  lm_bg <- length(idx) * r2_bg
  p_bg_lm <- stats::pchisq(lm_bg, df = q, lower.tail = FALSE)

  mod_bg0 <- if (ncol(X_bg) > 0L) {
    df_bg0 <- as.data.frame(X_bg)
    df_bg0$u_t <- u[idx]
    stats::lm(u_t ~ ., data = df_bg0)
  } else {
    stats::lm(u[idx] ~ 1)
  }
  ssr0 <- sum(stats::resid(mod_bg0)^2)
  ssr1 <- sum(stats::resid(mod_bg)^2)
  f_bg <- ((ssr0 - ssr1) / q) / (ssr1 / mod_bg$df.residual)
  p_bg_f <- stats::pf(f_bg, q, mod_bg$df.residual, lower.tail = FALSE)

  # Ljung-Box Q (Ljung & Box, 1978; Yuksel & Aydede, seção 28.6)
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
    f_bg = f_bg,
    p_bg_f = p_bg_f,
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
    omega <- omega + purrr::reduce(termos, `+`)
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

estimar_fgls_ar1 <- function(y, X, metodo = c("pw", "co"), max_iter = 25L, tol = 1e-6) {
  metodo <- match.arg(metodo)
  n <- length(y)
  mod_init <- stats::lm.fit(X, y)
  u <- mod_init$residuals
  rho_init <- sum(u[-1L] * u[-n]) / sum(u[-n]^2)

  montar_quase_diff <- function(rho_cur) {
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
    list(ajuste = ajuste, y_t = y_t, X_t = X_t, rho_usado = rho_c, rho_prox = rho_novo)
  }

  estado <- purrr::reduce(seq_len(max_iter), \(acc, iter) {
    if (isTRUE(acc$parou)) return(acc)
    res <- montar_quase_diff(acc$rho_prox)
    parou <- abs(res$rho_prox - res$rho_usado) < tol
    c(res, list(parou = parou))
  }, .init = list(rho_prox = rho_init, parou = FALSE))

  # Garante sincronia exata entre rho reportado e regressão quase-diferenciada
  final <- montar_quase_diff(estado$rho_prox)
  X_t <- final$X_t
  b <- final$ajuste$coefficients
  res_t <- final$ajuste$residuals
  gl <- nrow(X_t) - ncol(X_t)
  s2 <- sum(res_t^2) / gl
  ep <- sqrt(diag(s2 * solve(crossprod(X_t))))
  t_val <- b / ep
  p_val <- 2 * stats::pt(abs(t_val), df = gl, lower.tail = FALSE)

  list(
    rho = final$rho_usado,
    tabela = data.frame(
      termo = colnames(X),
      estimativa = as.numeric(b),
      ep = as.numeric(ep),
      t_val = as.numeric(t_val),
      p_val = as.numeric(p_val)
    )
  )
}

# Aba 4: Para ir além — Cointegração/DOLS/ECM, ARCH(1) e Previsão fora da amostra

simular_cointegracao_ecm <- function(n = 120L, cointegrada = TRUE, beta = 1.2,
                                     delta_ecm = -0.35, sigma = 0.7, base_z = NULL) {
  burn <- 20L
  n_tot <- burn + n
  if (is.null(base_z)) base_z <- gerar_base_ts(max(n_tot, 260L), 2L, 2046L)
  ex_all <- 0.8 * base_z[seq_len(n_tot), 1L]
  ey_all <- sigma * base_z[seq_len(n_tot), 2L]

  ex <- ex_all[(burn + 1L):n_tot]
  ey <- ey_all[(burn + 1L):n_tot]
  x <- cumsum(ex)

  if (cointegrada) {
    # Equilíbrio de longo prazo: y_t = 2 + beta * x_t + s_t, com s_t AR(1) estacionário
    rho_s <- 1 + delta_ecm
    s_all <- as.numeric(stats::filter(ey_all, filter = rho_s, method = "recursive"))
    s <- s_all[(burn + 1L):n_tot]
    y <- 2.0 + beta * x + s
  } else {
    y <- 2.0 + cumsum(ey)
  }

  # Passo 1 Engle-Granger (Wooldridge, eq. 18.31)
  mod_eg <- stats::lm(y ~ x)
  s_eg <- summary(mod_eg)$coefficients["x", ]
  u_hat <- stats::resid(mod_eg)
  adf_eg <- testar_adf(u_hat, lags = 1L, com_tendencia = FALSE)

  # Valores críticos assintóticos de Engle-Granger (Wooldridge, Tabela 18.4, p. 647)
  crit_eg <- c(`1%` = -3.90, `2.5%` = -3.59, `5%` = -3.34, `10%` = -3.04)
  rejeita_eg <- adf_eg$t_stat < crit_eg[["5%"]]

  # Estimador de avanços e defasagens / DOLS (Stock & Watson, 1993; Wooldridge, eq. 18.35)
  dx_full <- diff(x)
  # Para t = 3..(n-1), dx_t = dx_full[t-1], dx_{t-1} = dx_full[t-2], dx_{t+1} = dx_full[t]
  idx_dols <- 3L:(n - 1L)
  df_dols <- data.frame(
    y = y[idx_dols],
    x = x[idx_dols],
    dx_0 = dx_full[idx_dols - 1L],
    dx_lag1 = dx_full[idx_dols - 2L],
    dx_lead1 = dx_full[idx_dols]
  )
  mod_dols <- stats::lm(y ~ x + dx_0 + dx_lag1 + dx_lead1, data = df_dols)
  nw_dols <- estimar_newey_west(mod_dols, g = 3L)
  linha_dols <- nw_dols[nw_dols$termo == "x", ]

  # Passo 2 ECM (eq. 18.38) vs. modelo puro em primeiras diferenças (eq. 18.36)
  dy <- diff(y)
  dx <- diff(x)
  u_lag <- u_hat[-n]
  mod_ecm <- stats::lm(dy ~ dx + u_lag)
  s_ecm <- summary(mod_ecm)$coefficients
  mod_fd <- stats::lm(dy ~ dx)
  s_fd <- summary(mod_fd)$coefficients["dx", ]

  list(
    df = data.frame(t = seq_len(n), x = x, y = y, u_hat = u_hat),
    beta_verd = if (cointegrada) beta else 0.0,
    beta_eg = as.numeric(s_eg[["Estimate"]]),
    ep_eg_ingenuo = as.numeric(s_eg[["Std. Error"]]),
    r2_eg = summary(mod_eg)$r.squared,
    beta_dols = linha_dols$estimativa,
    ep_dols_hac = linha_dols$ep,
    p_dols_hac = linha_dols$p_val,
    t_eg = adf_eg$t_stat,
    crit_eg = crit_eg,
    rejeita_eg = rejeita_eg,
    delta_ecm_est = as.numeric(s_ecm["u_lag", "Estimate"]),
    delta_ecm_ep = as.numeric(s_ecm["u_lag", "Std. Error"]),
    delta_ecm_t = as.numeric(s_ecm["u_lag", "t value"]),
    delta_ecm_p = as.numeric(s_ecm["u_lag", "Pr(>|t|)"]),
    gamma_dx_ecm = as.numeric(s_ecm["dx", "Estimate"]),
    ep_dx_ecm = as.numeric(s_ecm["dx", "Std. Error"]),
    gamma_dx_fd = as.numeric(s_fd[["Estimate"]]),
    ep_dx_fd = as.numeric(s_fd[["Std. Error"]])
  )
}

simular_arch1 <- function(n = 200L, alpha0 = 0.25, alpha1 = 0.75, base_z = NULL) {
  burn <- 20L
  n_tot <- burn + n
  if (is.null(base_z)) base_z <- gerar_base_ts(max(n_tot, 260L), 1L, 2047L)
  z_all <- base_z[seq_len(n_tot), 1L]

  # Inicializa na variância incondicional estacionária alpha0 / (1 - alpha1) (Wooldridge, eq. 12.49)
  var_incond <- alpha0 / max(1e-4, 1 - alpha1)
  u_all <- purrr::accumulate(
    z_all[-1L],
    \(u_prev, z_t) sqrt(alpha0 + alpha1 * u_prev^2) * z_t,
    .init = sqrt(var_incond) * z_all[1L]
  )
  u <- u_all[(burn + 1L):n_tot]

  u2 <- u^2
  mod_arch <- stats::lm(u2[-1L] ~ u2[-n])
  sum_arch <- summary(mod_arch)
  s_arch <- sum_arch$coefficients["u2[-n]", ]
  lm_arch <- (n - 1L) * sum_arch$r.squared
  p_lm_arch <- stats::pchisq(lm_arch, df = 1L, lower.tail = FALSE)

  acf_u <- calcular_acf_pacf(u, lag_max = 12L)$df
  acf_u2 <- calcular_acf_pacf(u2, lag_max = 12L)$df

  # Sob ARCH a banda ±1,96/√n subestima a variância de ρ̂ₕ(u); a banda robusta à
  # heterocedasticidade usa Var(ρ̂ₕ) ≈ Σ ũₜ² ũₜ₋ₕ² / (Σ ũₜ²)², com ũ = u − ū
  u_c <- u - mean(u)
  ic_rob <- purrr::map_dbl(acf_u$lag, \(h) {
    1.96 * sqrt(sum(u_c[(h + 1L):n]^2 * u_c[1L:(n - h)]^2)) / sum(u_c^2)
  })

  df_acf <- data.frame(
    lag = acf_u$lag,
    acf_u = acf_u$acf,
    acf_u2 = acf_u2$acf,
    ic = acf_u$ic,
    ic_rob = ic_rob
  )

  list(
    df = data.frame(t = seq_len(n), u = u, u2 = u2),
    df_acf = df_acf,
    alpha0 = alpha0,
    alpha1_verd = alpha1,
    var_teorica = var_incond,
    var_amostral = mean(u2),
    alpha1_est = as.numeric(s_arch[["Estimate"]]),
    ep_alpha1 = as.numeric(s_arch[["Std. Error"]]),
    t_alpha1 = as.numeric(s_arch[["t value"]]),
    p_alpha1 = as.numeric(s_arch[["Pr(>|t|)"]]),
    lm_arch = lm_arch,
    p_lm_arch = p_lm_arch
  )
}

simular_previsao_oos <- function(n_treino = 80L, h = 12L, rho = 0.75,
                                 amp_saz = 1.2, sigma = 0.9, base_z = NULL) {
  burn <- 20L
  n_tot <- n_treino + h
  n_sim <- burn + n_tot
  if (is.null(base_z)) base_z <- gerar_base_ts(max(n_sim, 260L), 1L, 2048L)
  e_all <- sigma * base_z[seq_len(n_sim), 1L]

  t_idx <- seq_len(n_tot)
  trim <- ((t_idx - 1L) %% 4L) + 1L
  pesos_trim <- c(-0.9, 0.4, 1.0, -0.5)
  ar_all <- as.numeric(stats::filter(e_all, filter = rho, method = "recursive"))
  ar_comp <- ar_all[(burn + 1L):n_sim]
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

  # 1) Média simples (MEAN — Yuksel & Aydede, seção 28.6)
  prev_mean <- rep(mean(df_tr$y), h)

  # 2) Ingênuo / passeio aleatório (último valor observado y_n — Wooldridge, eq. 11.22)
  prev_naive <- rep(df_tr$y[n_treino], h)

  # 3) Tendência + Sazonalidade (TSLM — Wooldridge, seção 18.5; Yuksel & Aydede, seção 28.6)
  mod_tslm <- stats::lm(y ~ t + q2 + q3 + q4, data = df_tr)
  prev_tslm <- as.numeric(stats::predict(mod_tslm, newdata = df_te))

  # 4) TSLM + AR(1) recursivo (Wooldridge, eqs. 18.55–18.56)
  res_tr <- stats::resid(mod_tslm)
  rho_hat <- sum(res_tr[-1L] * res_tr[-n_treino]) / sum(res_tr[-n_treino]^2)
  rho_hat <- max(-0.95, min(0.95, rho_hat))
  e_ar <- res_tr[-1L] - rho_hat * res_tr[-n_treino]
  s2_ar <- sum(e_ar^2) / max(1L, n_treino - 6L)

  # EP da média prevista pelo TSLM sob erro AR(1): o se.fit de predict() supõe erros
  # independentes e subestima a incerteza da tendência quando ρ é alto (Wooldridge, eq. 12.4)
  X_tr <- stats::model.matrix(mod_tslm)
  X_te <- stats::model.matrix(~ t + q2 + q3 + q4, data = df_te)
  omega_ar <- (s2_ar / (1 - rho_hat^2)) * rho_hat^abs(outer(seq_len(n_treino), seq_len(n_treino), `-`))
  pao <- solve(crossprod(X_tr))
  vcov_tslm <- pao %*% crossprod(X_tr, omega_ar %*% X_tr) %*% pao
  se_tslm <- sqrt(rowSums((X_te %*% vcov_tslm) * X_te))

  horizontes <- seq_len(h)
  prev_ar <- prev_tslm + (rho_hat ^ horizontes) * res_tr[n_treino]

  # 5) TSLM + AR(1) direto: um modelo r_{t+s} ~ r_t por horizonte s = 1..h
  # (Taieb & Hyndman, 2012; Wooldridge, p. 661; Yuksel & Aydede, seção 29.1)
  prev_dir_res <- purrr::map_dbl(horizontes, \(s) {
    if (n_treino - s < 8L) return((rho_hat ^ s) * res_tr[n_treino])
    alvo <- res_tr[(s + 1L):n_treino]
    atrib <- res_tr[1L:(n_treino - s)]
    b_dir <- sum(alvo * atrib) / max(1e-10, sum(atrib^2))
    b_dir * res_tr[n_treino]
  })
  prev_direto <- prev_tslm + prev_dir_res

  # Variância aproximada do erro de previsão a h passos (eqs. 18.46 e 18.56):
  # incerteza da média condicional determinística + variância acumulada das inovações AR(1)
  # mais a incerteza de ρ̂ pelo método delta: Var(ρ̂ʰ rₙ) ≈ (h ρ̂ʰ⁻¹ rₙ)² (1 − ρ̂²)/(n − 1)
  var_rho <- (1 - rho_hat^2) / (n_treino - 1L)
  var_h <- purrr::map_dbl(horizontes, \(hh) {
    se_tslm[hh]^2 + s2_ar * sum((rho_hat ^ (0:(hh - 1L)))^2) +
      (hh * rho_hat^(hh - 1L) * res_tr[n_treino])^2 * var_rho
  })
  ic_inf <- prev_ar - 1.96 * sqrt(var_h)
  ic_sup <- prev_ar + 1.96 * sqrt(var_h)

  # O ganho do AR(1) sobre o TSLM some à medida que ρ̂ˢ → 0; por isso a tabela
  # traz também o MAE só nos primeiros passos (s ≤ 4)
  h_curto <- min(4L, h)
  metricas <- function(obs, prev) {
    err <- obs - prev
    c(rmse = sqrt(mean(err^2)), mae = mean(abs(err)), mae_curto = mean(abs(err[seq_len(h_curto)])))
  }

  previsoes <- list(prev_mean, prev_naive, prev_tslm, prev_ar, prev_direto)
  m_todos <- purrr::map(previsoes, \(p) metricas(df_te$y, p))

  list(
    treino = df_tr,
    teste = data.frame(
      t = df_te$t,
      y_obs = df_te$y,
      prev_mean = prev_mean,
      prev_naive = prev_naive,
      prev_tslm = prev_tslm,
      prev_ar = prev_ar,
      prev_direto = prev_direto,
      ic_inf = ic_inf,
      ic_sup = ic_sup
    ),
    metricas = data.frame(
      modelo = c("mean", "naive", "tslm", "ar_tslm", "dir_tslm"),
      rmse = purrr::map_dbl(m_todos, "rmse"),
      mae = purrr::map_dbl(m_todos, "mae"),
      mae_curto = purrr::map_dbl(m_todos, "mae_curto")
    ),
    h_curto = h_curto,
    rho_hat = rho_hat
  )
}
