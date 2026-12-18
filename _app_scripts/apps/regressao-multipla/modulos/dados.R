# =============================================================================
# Script:  dados.R (cálculos puros e simulações de Regressão linear múltipla)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-18
#
# Entrada:
#   - Parâmetros e escolhas fornecidos pelos módulos de interface
# Saída:
#   - Funções puras de decomposição Frisch-Waugh-Lovell, viés de variável omitida
#     (OVB), testes F de exclusão conjunta e restrições lineares (SSR e R²),
#     multicolinearidade (VIF) e elipse amostral, diagnóstico de alavancagem e
#     influência, especificação quadrática e interação centrada, variáveis dummies
#     e teste de Chow, erros-padrão robustos HC0-HC3, maus controles/colisores e
#     seleção vs. regularização Ridge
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

sprintf_p <- function(...) {
  gsub("= <", "<", sprintf(...), fixed = TRUE)
}

fmt_p_app <- function(p) {
  purrr::map_chr(p, \(val) {
    if (!is.finite(val)) return("—")
    if (val < 0.0001) tr("< 0,0001", "< 0.0001") else fmt_num(val, 4)
  })
}

# Gera matriz padronizada base para manter a amostra estável ao mover sliders
gerar_base_padrao <- function(n_max = 300L, ncol_z = 5L, semente = 2026L) {
  withr::with_seed(semente, {
    matrix(stats::rnorm(n_max * ncol_z), nrow = n_max, ncol = ncol_z)
  })
}

# Aba 1: Efeitos parciais, Frisch-Waugh-Lovell e OVB

presets_fwl <- function() {
  list(
    ovb_pos = list(
      rotulo = tr("Viés positivo de variável omitida (OVB)", "Positive omitted variable bias (OVB)"),
      rho = 0.65, beta1 = 1.2, beta2 = 1.5, sigma = 1.1,
      nota = tr(
        "X₁ e X₂ têm correlação positiva (ρ = 0,65) e ambos aumentam Y. Omitir X₂ empurra β̃₁ para cima.",
        "X₁ and X₂ are positively correlated (ρ = 0.65) and both raise Y. Omitting X₂ biases β̃₁ upward."
      )
    ),
    espuria = list(
      rotulo = tr("Associação espúria (causa comum)", "Spurious association (common cause)"),
      rho = 0.78, beta1 = 0.0, beta2 = 1.8, sigma = 1.0,
      nota = tr(
        "Inspirado em McElreath (seção 5.1): β₁ verdadeiro é zero, mas ρ(X₁, X₂) = 0,78 cria inclinação bivariada forte que some ao controlar X₂.",
        "Inspired by McElreath (sec. 5.1): true β₁ is zero, yet ρ(X₁, X₂) = 0.78 creates a strong bivariate slope that vanishes once X₂ is controlled."
      )
    ),
    mascarada = list(
      rotulo = tr("Relação mascarada (variável supressora)", "Masked relationship (suppressor variable)"),
      rho = 0.78, beta1 = 1.6, beta2 = -1.6, sigma = 0.9,
      nota = tr(
        "Inspirado em Agresti e Finlay (seção 10.3) e McElreath (seção 5.2): X₁ e X₂ têm efeitos opostos e correlação positiva, quase se anulando no modelo curto.",
        "Inspired by Agresti and Finlay (sec. 10.3) and McElreath (sec. 5.2): X₁ and X₂ have opposite effects and positive correlation, nearly cancelling out in the short regression."
      )
    ),
    simpson = list(
      rotulo = tr("Inversão de sinal (paradoxo de Simpson)", "Sign reversal (Simpson's paradox)"),
      rho = 0.82, beta1 = -1.0, beta2 = 2.2, sigma = 0.9,
      nota = tr(
        "Como no Exemplo 11.1 de Agresti e Finlay: a inclinação bivariada é positiva, mas o efeito parcial de X₁ controlando X₂ é negativo.",
        "As in Agresti and Finlay Example 11.1: the bivariate slope is positive, yet the partial effect of X₁ controlling for X₂ is negative."
      )
    )
  )
}

simular_fwl <- function(n = 120L, rho = 0.65, beta1 = 1.2, beta2 = 1.5, sigma = 1.1,
                        base_z = gerar_base_padrao(300L, 3L, 2026L)) {
  n <- max(20L, min(as.integer(n), nrow(base_z)))
  z1 <- base_z[seq_len(n), 1L]
  z2 <- base_z[seq_len(n), 2L]
  eps <- base_z[seq_len(n), 3L]

  x1 <- z1
  x2 <- rho * z1 + sqrt(max(0, 1 - rho^2)) * z2
  y <- 1.0 + beta1 * x1 + beta2 * x2 + sigma * eps

  data.frame(x1 = x1, x2 = x2, y = y, stringsAsFactors = FALSE)
}

calcular_fwl_ovb <- function(df) {
  mod_longo <- stats::lm(y ~ x1 + x2, data = df)
  mod_curto <- stats::lm(y ~ x1, data = df)
  mod_aux_x1 <- stats::lm(x1 ~ x2, data = df)
  mod_aux_y <- stats::lm(y ~ x2, data = df)
  mod_aux_x2_x1 <- stats::lm(x2 ~ x1, data = df)

  r_x1 <- stats::residuals(mod_aux_x1)
  r_y <- stats::residuals(mod_aux_y)

  beta_longo <- stats::coef(mod_longo)
  beta_curto <- stats::coef(mod_curto)
  sum_longo <- summary(mod_longo)$coefficients
  sum_curto <- summary(mod_curto)$coefficients

  beta1_hat <- unname(beta_longo[["x1"]])
  beta2_hat <- unname(beta_longo[["x2"]])
  beta1_til <- unname(beta_curto[["x1"]])
  delta_til <- unname(stats::coef(mod_aux_x2_x1)[["x1"]])

  beta1_fwl <- sum(r_x1 * r_y) / sum(r_x1^2)
  vies_ovb <- beta2_hat * delta_til

  s_y <- stats::sd(df$y)
  s_x1 <- stats::sd(df$x1)
  s_x2 <- stats::sd(df$x2)

  list(
    n = nrow(df),
    df = cbind(df, r_x1 = r_x1, r_y = r_y, y_hat_curto = stats::fitted(mod_curto), y_hat_longo = stats::fitted(mod_longo)),
    beta0_hat = unname(beta_longo[["(Intercept)"]]),
    beta1_hat = beta1_hat,
    beta2_hat = beta2_hat,
    ep_beta1_hat = unname(sum_longo["x1", "Std. Error"]),
    ep_beta2_hat = unname(sum_longo["x2", "Std. Error"]),
    t_beta1_hat = unname(sum_longo["x1", "t value"]),
    p_beta1_hat = unname(sum_longo["x1", "Pr(>|t|)"]),
    beta1_til = beta1_til,
    ep_beta1_til = unname(sum_curto["x1", "Std. Error"]),
    t_beta1_til = unname(sum_curto["x1", "t value"]),
    p_beta1_til = unname(sum_curto["x1", "Pr(>|t|)"]),
    beta1_fwl = beta1_fwl,
    delta_til = delta_til,
    vies_ovb = vies_ovb,
    r2_curto = summary(mod_curto)$r.squared,
    r2_longo = summary(mod_longo)$r.squared,
    r2_adj_longo = summary(mod_longo)$adj.r.squared,
    cor_x1_x2 = stats::cor(df$x1, df$x2),
    r_parcial_yx1 = stats::cor(r_y, r_x1),
    b1_pad = beta1_hat * (s_x1 / s_y),
    b2_pad = beta2_hat * (s_x2 / s_y)
  )
}

# Aba 2: Inferência, R² ajustado e Teste F de restrições múltiplas

simular_inferencia_k <- function(n = 50L, beta1 = 0.6, beta2 = 0.4, beta3 = 0.0, beta4 = 0.0,
                                 rho_12 = 0.96, sigma = 1.2,
                                 base_z = gerar_base_padrao(300L, 5L, 2027L)) {
  n <- max(25L, min(as.integer(n), nrow(base_z)))
  z1 <- base_z[seq_len(n), 1L]
  z2 <- base_z[seq_len(n), 2L]
  x3 <- base_z[seq_len(n), 3L]
  x4 <- base_z[seq_len(n), 4L]
  eps <- base_z[seq_len(n), 5L]

  x1 <- z1
  x2 <- rho_12 * z1 + sqrt(max(0, 1 - rho_12^2)) * z2
  y <- 2.0 + beta1 * x1 + beta2 * x2 + beta3 * x3 + beta4 * x4 + sigma * eps

  data.frame(y = y, x1 = x1, x2 = x2, x3 = x3, x4 = x4, stringsAsFactors = FALSE)
}

calcular_teste_f_restricao <- function(df, excluidas = c("x3", "x4"), testar_igualdade = FALSE, alpha = 0.05) {
  vars_todas <- c("x1", "x2", "x3", "x4")
  mod_ur <- stats::lm(y ~ x1 + x2 + x3 + x4, data = df)
  sum_ur <- summary(mod_ur)
  n <- nrow(df)
  k <- length(vars_todas)
  df_ur <- stats::df.residual(mod_ur)
  ssr_ur <- sum(stats::residuals(mod_ur)^2)
  sst <- sum((df$y - mean(df$y))^2)
  r2_ur <- sum_ur$r.squared
  r2_adj_ur <- sum_ur$adj.r.squared

  if (isTRUE(testar_igualdade)) {
    df_rep <- df
    df_rep$z12 <- df$x1 + df$x2
    mod_rep <- stats::lm(y ~ x1 + z12 + x3 + x4, data = df_rep)
    mod_r <- stats::lm(y ~ z12 + x3 + x4, data = df_rep)
    q <- 1L
    tab_rep <- summary(mod_rep)$coefficients
    theta_hat <- unname(tab_rep["x1", "Estimate"])
    ep_theta <- unname(tab_rep["x1", "Std. Error"])
    t_theta <- unname(tab_rep["x1", "t value"])
  } else {
    mantidas <- setdiff(vars_todas, excluidas)
    if (length(mantidas) == 0L) {
      mod_r <- stats::lm(y ~ 1, data = df)
    } else {
      f_r <- stats::as.formula(paste("y ~", paste(mantidas, collapse = " + ")))
      mod_r <- stats::lm(f_r, data = df)
    }
    q <- max(1L, length(excluidas))
    theta_hat <- NA_real_
    ep_theta <- NA_real_
    t_theta <- NA_real_
  }

  ssr_r <- sum(stats::residuals(mod_r)^2)
  r2_r <- summary(mod_r)$r.squared
  r2_adj_r <- summary(mod_r)$adj.r.squared

  f_ssr <- ((ssr_r - ssr_ur) / q) / (ssr_ur / df_ur)
  f_r2 <- ((r2_ur - r2_r) / q) / ((1 - r2_ur) / df_ur)
  f_crit <- stats::qf(1 - alpha, df1 = q, df2 = df_ur)
  p_val <- stats::pf(f_ssr, df1 = q, df2 = df_ur, lower.tail = FALSE)

  t_crit <- stats::qt(1 - alpha / 2, df = df_ur)
  coefs_tab <- as.data.frame(sum_ur$coefficients)
  coefs_df <- data.frame(
    termo = rownames(coefs_tab),
    estimativa = coefs_tab$Estimate,
    ep = coefs_tab$`Std. Error`,
    t_val = coefs_tab$`t value`,
    p_val = coefs_tab$`Pr(>|t|)`,
    ic_inf = coefs_tab$Estimate - t_crit * coefs_tab$`Std. Error`,
    ic_sup = coefs_tab$Estimate + t_crit * coefs_tab$`Std. Error`,
    stringsAsFactors = FALSE
  )

  list(
    n = n,
    k = k,
    q = q,
    df_ur = df_ur,
    sst = sst,
    ssr_ur = ssr_ur,
    ssr_r = ssr_r,
    r2_ur = r2_ur,
    r2_r = r2_r,
    r2_adj_ur = r2_adj_ur,
    r2_adj_r = r2_adj_r,
    f_global = unname(sum_ur$fstatistic[["value"]]),
    p_global = stats::pf(unname(sum_ur$fstatistic[["value"]]), k, df_ur, lower.tail = FALSE),
    f_ssr = f_ssr,
    f_r2 = f_r2,
    f_crit = f_crit,
    p_val = p_val,
    rejeita = f_ssr > f_crit,
    alpha = alpha,
    testar_igualdade = testar_igualdade,
    theta_hat = theta_hat,
    ep_theta = ep_theta,
    t_theta = t_theta,
    coefs = coefs_df
  )
}

# Aba 3: Multicolinearidade (VIF), diagnóstico de influência e não linearidade

simular_vif_diag <- function(n = 60L, rho_12 = 0.85, sigma = 1.0,
                             x_inf = 3.5, y_inf = 0.0, incluir_inf = FALSE,
                             base_z = gerar_base_padrao(200L, 4L, 2028L)) {
  n <- max(20L, min(as.integer(n), nrow(base_z)))
  z1 <- base_z[seq_len(n), 1L]
  z2 <- base_z[seq_len(n), 2L]
  x3 <- base_z[seq_len(n), 3L]
  eps <- base_z[seq_len(n), 4L]

  x1 <- z1
  x2 <- rho_12 * z1 + sqrt(max(0, 1 - rho_12^2)) * z2
  y <- 1.5 + 1.0 * x1 + 1.0 * x2 + 0.8 * x3 + sigma * eps

  df <- data.frame(x1 = x1, x2 = x2, x3 = x3, y = y, influente = FALSE, stringsAsFactors = FALSE)
  if (isTRUE(incluir_inf)) {
    df[n, c("x1", "x2", "x3", "y")] <- c(x_inf, -x_inf * 0.5, 0.2, y_inf)
    df$influente[n] <- TRUE
  }
  df
}

calcular_vif_e_diag <- function(df) {
  mod <- stats::lm(y ~ x1 + x2 + x3, data = df)
  n <- nrow(df)
  p <- length(stats::coef(mod))
  vars <- c("x1", "x2", "x3")

  vifs <- purrr::map(vars, \(v) {
    outros <- setdiff(vars, v)
    f_aux <- stats::as.formula(paste(v, "~", paste(outros, collapse = " + ")))
    r2_j <- summary(stats::lm(f_aux, data = df))$r.squared
    vif_j <- 1 / max(1e-12, 1 - r2_j)
    tab <- summary(mod)$coefficients
    data.frame(
      variavel = v,
      beta_hat = unname(tab[v, "Estimate"]),
      ep = unname(tab[v, "Std. Error"]),
      t_val = unname(tab[v, "t value"]),
      p_val = unname(tab[v, "Pr(>|t|)"]),
      r2_j = r2_j,
      vif = vif_j,
      stringsAsFactors = FALSE
    )
  }) |> purrr::list_rbind()

  h_ii <- stats::hatvalues(mod)
  r_stud <- stats::rstudent(mod)
  cook_d <- stats::cooks.distance(mod)
  dfb <- stats::dfbetas(mod)
  dfb_max <- do.call(pmax, as.data.frame(abs(dfb[, -1L, drop = FALSE])))

  diag_df <- data.frame(
    id = seq_len(n),
    y = df$y,
    y_hat = stats::fitted(mod),
    residuo = stats::residuals(mod),
    h_ii = h_ii,
    r_stud = r_stud,
    cook_d = cook_d,
    dfb_max = dfb_max,
    influente = df$influente,
    stringsAsFactors = FALSE
  )

  list(
    n = n,
    p = p,
    h_corte = 3 * p / n,
    cook_corte = 4 / n,
    r2 = summary(mod)$r.squared,
    s_e = summary(mod)$sigma,
    vifs = vifs,
    diag = diag_df
  )
}

simular_elipse_vif <- function(n = 60L, rho_12 = 0.85, sigma = 1.0, n_rep = 200L, semente = 2029L) {
  withr::with_seed(semente, {
    z1 <- stats::rnorm(n)
    z2 <- stats::rnorm(n)
    x1 <- z1
    x2 <- rho_12 * z1 + sqrt(max(0, 1 - rho_12^2)) * z2
    X <- cbind(1, x1, x2)
    P <- solve(crossprod(X), t(X))
    E <- matrix(stats::rnorm(n * n_rep, sd = sigma), nrow = n, ncol = n_rep)
    Y <- 1.5 + 1.0 * x1 + 1.0 * x2 + E
    B <- P %*% Y
    out <- data.frame(
      b1 = B[2L, ],
      b2 = B[3L, ],
      soma = B[2L, ] + B[3L, ],
      stringsAsFactors = FALSE
    )
    # VIF do mesmo desenho X usado nas réplicas (com dois regressores, R²ⱼ = r²)
    attr(out, "vif") <- 1 / (1 - stats::cor(x1, x2)^2)
    out
  })
}

ajustar_quad_interacao <- function(n = 100L, b1 = 2.0, b2 = -0.7, b3 = 0.6, centrar = FALSE,
                                   base_z = gerar_base_padrao(200L, 3L, 2030L)) {
  n <- max(30L, min(as.integer(n), nrow(base_z)))
  x1 <- base_z[seq_len(n), 1L] + 2.0
  x2 <- base_z[seq_len(n), 2L] + 1.0
  eps <- base_z[seq_len(n), 3L]
  y <- 1.0 + b1 * x1 + b2 * (x1^2) + 0.8 * x2 + b3 * x1 * x2 + 0.9 * eps

  df <- data.frame(x1 = x1, x2 = x2, y = y, stringsAsFactors = FALSE)
  if (isTRUE(centrar)) {
    df$u1 <- df$x1 - mean(df$x1)
    df$u2 <- df$x2 - mean(df$x2)
    termos_vif <- c("u1", "I(u1^2)", "u2", "u1:u2")
    mod <- stats::lm(y ~ u1 + I(u1^2) + u2 + u1:u2, data = df)
  } else {
    termos_vif <- c("x1", "I(x1^2)", "x2", "x1:x2")
    mod <- stats::lm(y ~ x1 + I(x1^2) + x2 + x1:x2, data = df)
  }

  X_m <- stats::model.matrix(mod)[, -1L, drop = FALSE]
  vifs <- purrr::map_dbl(termos_vif, \(termo) {
    j <- which(colnames(X_m) == termo)
    r2_j <- summary(stats::lm(X_m[, j] ~ X_m[, -j, drop = FALSE]))$r.squared
    1 / max(1e-12, 1 - r2_j)
  })

  tab <- as.data.frame(summary(mod)$coefficients)

  # Vértice da parábola em X₁ com X₂ fixo na média, sempre na escala de X₁:
  # sem centragem, a inclinação linear em X̄₂ é b_x1 + b_x1:x2·X̄₂; com centragem,
  # u₂ = 0 em X̄₂ e basta somar X̄₁ de volta. Os dois caminhos dão o mesmo número.
  co <- stats::coef(mod)
  if (isTRUE(centrar)) {
    a1 <- co[["u1"]]
    a2 <- co[["I(u1^2)"]]
    desloc <- mean(df$x1)
  } else {
    a1 <- co[["x1"]] + co[["x1:x2"]] * mean(df$x2)
    a2 <- co[["I(x1^2)"]]
    desloc <- 0
  }
  vertice <- if (abs(b2) > 1e-6) desloc - a1 / (2 * a2) else NA_real_

  # Curvas ajustadas pelo modelo em X₂ = média de cada metade (abaixo/acima da mediana)
  alto <- df$x2 >= stats::median(df$x2)
  niveis_x2 <- c(baixo = mean(df$x2[!alto]), alto = mean(df$x2[alto]))
  grade_x1 <- seq(min(df$x1), max(df$x1), length.out = 80L)
  curvas <- purrr::imap(niveis_x2, \(v, nome) {
    nd <- data.frame(x1 = grade_x1, x2 = v)
    nd$u1 <- nd$x1 - mean(df$x1)
    nd$u2 <- nd$x2 - mean(df$x2)
    data.frame(grupo = nome, x1 = grade_x1, y_hat = unname(stats::predict(mod, newdata = nd)), stringsAsFactors = FALSE)
  }) |> purrr::list_rbind()

  list(
    df = cbind(df, y_hat = stats::fitted(mod), grupo = ifelse(alto, "alto", "baixo")),
    curvas = curvas,
    tabela = data.frame(
      termo = rownames(tab),
      estimativa = tab$Estimate,
      ep = tab$`Std. Error`,
      t_val = tab$`t value`,
      p_val = tab$`Pr(>|t|)`,
      vif = c(NA_real_, vifs),
      stringsAsFactors = FALSE
    ),
    vertice = vertice,
    r2 = summary(mod)$r.squared
  )
}

# Aba 4: Para ir além (Dummies & Chow, HC0-HC3, Mau controle/Colisor, Seleção vs Ridge)

calcular_hc_multipla <- function(mod) {
  X <- stats::model.matrix(mod)
  u <- stats::residuals(mod)
  h <- stats::hatvalues(mod)
  n <- nrow(X)
  p <- ncol(X)
  bread <- solve(crossprod(X))

  ep_mqo <- sqrt(diag(bread) * (sum(u^2) / (n - p)))
  pesos <- list(
    HC0 = u^2,
    HC1 = (n / (n - p)) * u^2,
    HC2 = u^2 / pmax(1e-8, 1 - h),
    HC3 = u^2 / pmax(1e-8, (1 - h)^2)
  )

  eps_hc <- purrr::map(pesos, \(w) {
    meat <- crossprod(X * sqrt(w))
    sqrt(diag(bread %*% meat %*% bread))
  })

  data.frame(
    termo = colnames(X),
    estimativa = unname(stats::coef(mod)),
    MQO = unname(ep_mqo),
    HC0 = unname(eps_hc$HC0),
    HC1 = unname(eps_hc$HC1),
    HC2 = unname(eps_hc$HC2),
    HC3 = unname(eps_hc$HC3),
    stringsAsFactors = FALSE
  )
}

simular_chow_dummies <- function(n_g = 60L, diff_int = 1.5, diff_inc = 0.8, semente = 2031L) {
  withr::with_seed(semente, {
    n_g <- as.integer(n_g)
    x0 <- stats::runif(n_g, 0, 5)
    x1 <- stats::runif(n_g, 0, 5)
    y0 <- 2.0 + 1.0 * x0 + stats::rnorm(n_g, sd = 1.0)
    y1 <- (2.0 + diff_int) + (1.0 + diff_inc) * x1 + stats::rnorm(n_g, sd = 1.0)

    df <- data.frame(
      x = c(x0, x1),
      d = rep(c(0, 1), each = n_g),
      y = c(y0, y1),
      stringsAsFactors = FALSE
    )

    mod_pool <- stats::lm(y ~ x, data = df)
    mod_int <- stats::lm(y ~ x + d, data = df)
    mod_full <- stats::lm(y ~ x * d, data = df)

    ssr_p <- sum(stats::residuals(mod_pool)^2)
    ssr_0 <- sum(stats::residuals(stats::lm(y ~ x, data = df[df$d == 0, ]))^2)
    ssr_1 <- sum(stats::residuals(stats::lm(y ~ x, data = df[df$d == 1, ]))^2)
    df2 <- 2L * n_g - 4L
    f_chow <- ((ssr_p - (ssr_0 + ssr_1)) / 2L) / ((ssr_0 + ssr_1) / df2)
    p_chow <- stats::pf(f_chow, 2L, df2, lower.tail = FALSE)

    list(
      df = df,
      mod_pool = mod_pool,
      mod_int = mod_int,
      mod_full = mod_full,
      f_chow = f_chow,
      p_chow = p_chow,
      df2 = df2
    )
  })
}

simular_hc_multipla <- function(n = 120L, hetero = 1.5, semente = 2032L) {
  withr::with_seed(semente, {
    x1 <- stats::rnorm(n)
    x2 <- 0.5 * x1 + stats::rnorm(n, sd = 0.8)
    sd_u <- 0.6 * exp(hetero * 0.35 * x1)
    y <- 1.0 + 1.2 * x1 - 0.8 * x2 + stats::rnorm(n, sd = sd_u)
    df <- data.frame(y = y, x1 = x1, x2 = x2, stringsAsFactors = FALSE)
    mod <- stats::lm(y ~ x1 + x2, data = df)
    list(df = df, tabela = calcular_hc_multipla(mod))
  })
}

simular_mau_controle <- function(n = 250L, tipo = c("bom", "mau_pos_trat", "colisor"), semente = 2033L) {
  tipo <- match.arg(tipo)
  withr::with_seed(semente, {
    if (tipo == "bom") {
      c_var <- stats::rnorm(n)
      d <- 0.8 * c_var + stats::rnorm(n, sd = 0.7)
      y <- 1.0 * d + 1.4 * c_var + stats::rnorm(n, sd = 0.8)
      nome_ctrl <- tr("Confundidor pré-tratamento C (C → D, C → Y)", "Pre-treatment confounder C (C → D, C → Y)")
      sigla <- "C"
    } else if (tipo == "mau_pos_trat") {
      u <- stats::rnorm(n)
      d <- stats::rnorm(n)
      c_var <- 1.1 * d + 1.2 * u + stats::rnorm(n, sd = 0.5)
      y <- 1.0 * d + 1.5 * u + stats::rnorm(n, sd = 0.7)
      nome_ctrl <- tr("Pós-tratamento M (D → M ← U → Y, U não observado)", "Post-treatment M (D → M ← U → Y, U unobserved)")
      sigla <- "M"
    } else {
      d <- stats::rnorm(n)
      y <- 1.0 * d + stats::rnorm(n, sd = 0.8)
      c_var <- 1.0 * d + 1.2 * y + stats::rnorm(n, sd = 0.5)
      nome_ctrl <- tr("Colisor K (D → K ← Y)", "Collider K (D → K ← Y)")
      sigla <- "K"
    }

    df <- data.frame(d = d, y = y, c_var = c_var, stringsAsFactors = FALSE)
    m_sem <- stats::lm(y ~ d, data = df)
    m_com <- stats::lm(y ~ d + c_var, data = df)

    list(
      tipo = tipo,
      nome_ctrl = nome_ctrl,
      sigla = sigla,
      beta_verdadeiro = 1.0,
      sem_ctrl = unname(stats::coef(m_sem)[["d"]]),
      ep_sem = unname(summary(m_sem)$coefficients["d", "Std. Error"]),
      com_ctrl = unname(stats::coef(m_com)[["d"]]),
      ep_com = unname(summary(m_com)$coefficients["d", "Std. Error"])
    )
  })
}

simular_selecao_ridge <- function(n = 50L, p = 8L, lambda = 8.0, semente = 2034L) {
  withr::with_seed(semente, {
    X <- matrix(stats::rnorm(n * p), nrow = n, ncol = p)
    colnames(X) <- paste0("x", seq_len(p))
    # Verdadeiro: apenas x1 e x2 têm sinal (0,8 e -0,6); x3..x8 são ruído puro
    beta_true <- c(0.8, -0.6, rep(0, p - 2L))
    y <- as.numeric(X %*% beta_true + stats::rnorm(n, sd = 1.2))
    df <- as.data.frame(X)
    df$y <- y

    mod_full <- stats::lm(y ~ ., data = df)
    # Backward elimination por P-valor > 0.05
    passo <- function(vars) {
      if (length(vars) == 0L) return(stats::lm(y ~ 1, data = df))
      f <- stats::as.formula(paste("y ~", paste(vars, collapse = " + ")))
      m <- stats::lm(f, data = df)
      tab <- summary(m)$coefficients[-1L, , drop = FALSE]
      if (nrow(tab) == 0L || max(tab[, 4L]) <= 0.05) return(m)
      sai <- rownames(tab)[which.max(tab[, 4L])]
      passo(setdiff(vars, sai))
    }
    mod_back <- passo(colnames(X))

    Xc <- scale(X, center = TRUE, scale = FALSE)
    yc <- y - mean(y)
    beta_ridge <- as.numeric(solve(crossprod(Xc) + diag(lambda, p), crossprod(Xc, yc)))

    b_back <- stats::coef(mod_back)[-1L]
    b_back_vec <- stats::setNames(rep(0, p), colnames(X))
    b_back_vec[names(b_back)] <- b_back

    p_back_vec <- stats::setNames(rep(NA_real_, p), colnames(X))
    tab_back <- summary(mod_back)$coefficients[-1L, , drop = FALSE]
    if (nrow(tab_back) > 0L) p_back_vec[rownames(tab_back)] <- tab_back[, 4L]

    data.frame(
      variavel = colnames(X),
      verdadeiro = beta_true,
      mqo = unname(stats::coef(mod_full)[-1L]),
      backward = unname(b_back_vec),
      p_backward = unname(p_back_vec),
      ridge = beta_ridge,
      stringsAsFactors = FALSE
    )
  })
}
