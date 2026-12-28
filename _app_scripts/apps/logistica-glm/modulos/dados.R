# =============================================================================
# Script:  dados.R (cálculos puros, presets e simulações de Logística e GLMs)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-28
#
# Entrada:
#   - Parâmetros e escolhas fornecidos pelos módulos de interface
# Saída:
#   - Presets verificados dos livros (Agresti & Finlay, Casella & Berger,
#     McElreath e Gelman et al.) e funções puras para LPM/HC1, Logit/Probit
#     (PEA/APE), inferência Wald vs. LRT, ROC/AUC/Youden, Poisson QMLE,
#     Binomial Negativa e ZIP via stats::optim(), Newton-Raphson/IRLS passo a
#     passo e regularização Cauchy(0, 2.5) via EM/IWLS (Gelman eqs. 16.7–16.11)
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

# Formata número em texto de saída evitando "= <" e "= >"
sprintf_p <- function(...) {
  gsub("= ([<>])", "\\1", sprintf(...))
}

# Formata probabilidade muito próxima de 0 ou 1 sem arredondar para 0,0000/1,0000
fmt_prob_glm <- function(p, digitos = 4) {
  limite <- 10^(-digitos)
  purrr::map_chr(p, \(val) {
    if (!is.finite(val)) return("—")
    if (val > 0 && val < limite) return(paste0("< ", fmt_num(limite, digitos)))
    if (val < 1 && val > 1 - limite) return(paste0("> ", fmt_num(1 - limite, digitos)))
    fmt_num(val, digitos)
  })
}

# Número muito grande em notação a × 10ⁿ (ex.: média da lognormal com σ = 10)
fmt_grande <- function(x, digitos = 2, limite = 1e6) {
  purrr::map_chr(x, \(val) {
    if (!is.finite(val)) return("—")
    if (abs(val) < limite) return(fmt_num(val, digitos))
    expoente <- floor(log10(abs(val)))
    sobrescrito <- chartr("0123456789-", "⁰¹²³⁴⁵⁶⁷⁸⁹⁻", as.character(expoente))
    paste0(fmt_num(val / 10^expoente, 1), " × 10", sobrescrito)
  })
}

# Aba 1: Resposta binária — LPM, Logit e Probit

# Agresti & Finlay (2009), Tabela 15.1 (pp. 485–486): 100 adultos italianos,
# renda anual (milhares de euros) e posse de cartão de crédito de viagem
dados_cartao_af <- function() {
  data.frame(
    x = c(12, 13, 14, 15, 16, 17, 19, 20, 21, 22, 24, 25,
          26, 29, 30, 32, 34, 35, 39, 40, 42, 47, 60, 65),
    n = c(1, 1, 8, 14, 9, 8, 5, 7, 2, 1, 2, 10,
          1, 1, 5, 6, 3, 5, 1, 1, 1, 1, 6, 1),
    s = c(0, 0, 2, 2, 0, 2, 1, 0, 0, 1, 0, 2,
          0, 0, 2, 6, 3, 3, 0, 0, 0, 0, 6, 1)
  )
}

# Casella & Berger (2002), Tabela 12.3.1 (p. 595): 23 voos de ônibus espacial
# antes do acidente do Challenger; temperatura (°F) e falha em anel O-ring
dados_challenger_cb <- function() {
  data.frame(
    voo = c(14, 9, 23, 10, 1, 5, 13, 15, 4, 3, 8, 17,
            2, 11, 6, 7, 16, 21, 19, 22, 12, 20, 18),
    x = c(53, 57, 58, 63, 66, 67, 67, 67, 68, 69, 70, 70,
          70, 70, 72, 73, 75, 75, 76, 76, 78, 79, 81),
    s = c(1, 1, 1, 1, 0, 0, 0, 0, 0, 0, 0, 0,
          1, 1, 0, 0, 0, 1, 0, 0, 0, 0, 0),
    n = rep(1L, 23L)
  )
}

# Base latente reutilizável para simulação binária (preserva indivíduos ao variar n, α ou β)
gerar_base_binaria <- function(n_max = 500L, semente = 2026L) {
  withr::with_seed(semente, {
    list(
      z = stats::rnorm(n_max),
      u = stats::runif(n_max)
    )
  })
}

# Simulação de resposta binária com modelo logístico verdadeiro (representação latente)
simular_binaria <- function(n = 250L, alpha = -0.5, beta = 1.8, sd_x = 1.5,
                            semente = 2026L, base = NULL) {
  if (is.null(base)) base <- gerar_base_binaria(n_max = max(500L, as.integer(n)), semente = semente)
  idx <- seq_len(as.integer(n))
  x <- sd_x * base$z[idx]
  p_verd <- stats::plogis(alpha + beta * x)
  y <- as.integer(base$u[idx] < p_verd)
  data.frame(x = x, s = y, n = rep(1L, as.integer(n)), p_verd = p_verd)
}

# Expande tabela agrupada (x, s, n) em observações individuais (x, y)
expandir_binaria <- function(df) {
  x_ind <- unlist(purrr::pmap(list(df$x, df$s, df$n), \(xv, sv, nv) rep(xv, nv)), use.names = FALSE)
  y_ind <- unlist(purrr::pmap(list(df$s, df$n), \(sv, nv) c(rep(1L, sv), rep(0L, nv - sv))), use.names = FALSE)
  data.frame(x = x_ind, y = y_ind)
}

# Erro-padrão robusto HC1 (White) para lm sem depender de pacote sandwich
ep_hc1_lm <- function(mod) {
  X <- stats::model.matrix(mod)
  u <- stats::resid(mod)
  n <- nrow(X)
  p <- ncol(X)
  if (n <= p) return(rep(NA_real_, p))
  bread <- tryCatch(solve(crossprod(X)), error = function(e) NULL)
  if (is.null(bread)) return(rep(NA_real_, p))
  meat <- crossprod(X, X * (u^2))
  vcov_hc1 <- (n / (n - p)) * bread %*% meat %*% bread
  sqrt(pmax(diag(vcov_hc1), 0))
}

# Ajusta LPM (com EP robusto HC1), Logit e Probit e calcula métricas de escala
ajustar_binaria_comp <- function(df, x0 = NULL, dx = 1, nivel = 0.95) {
  df_ind <- expandir_binaria(df)
  n_tot <- nrow(df_ind)
  z_crit <- stats::qnorm(1 - (1 - nivel) / 2)

  mod_lpm <- stats::lm(y ~ x, data = df_ind)
  mod_logit <- stats::glm(y ~ x, family = stats::binomial(link = "logit"), data = df_ind)
  mod_probit <- stats::glm(y ~ x, family = stats::binomial(link = "probit"), data = df_ind)

  b_lpm <- stats::coef(mod_lpm)
  se_lpm_conv <- stats::coef(summary(mod_lpm))[, "Std. Error"]
  se_lpm_hc1 <- ep_hc1_lm(mod_lpm)

  b_logit <- stats::coef(mod_logit)
  se_logit <- stats::coef(summary(mod_logit))[, "Std. Error"]

  b_probit <- stats::coef(mod_probit)
  se_probit <- stats::coef(summary(mod_probit))[, "Std. Error"]

  x_bar <- mean(df_ind$x)
  if (is.null(x0) || !is.finite(x0)) x0 <- x_bar

  # Fatores de escala PEA e APE (Wooldridge, eqs. 17.14–17.15)
  eta_logit_all <- stats::predict(mod_logit, type = "link")
  eta_probit_all <- stats::predict(mod_probit, type = "link")

  pea_logit <- stats::dlogis(b_logit[[1]] + b_logit[[2]] * x_bar) * b_logit[[2]]
  ape_logit <- mean(stats::dlogis(eta_logit_all)) * b_logit[[2]]

  pea_probit <- stats::dnorm(b_probit[[1]] + b_probit[[2]] * x_bar) * b_probit[[2]]
  ape_probit <- mean(stats::dnorm(eta_probit_all)) * b_probit[[2]]

  # Ponto em que P(Y = 1) = 0,5 e inclinação local em x0
  x50_logit <- if (abs(b_logit[[2]]) > 1e-10) -b_logit[[1]] / b_logit[[2]] else NA_real_
  p_x0_logit <- stats::plogis(b_logit[[1]] + b_logit[[2]] * x0)
  p_x0_dx_logit <- stats::plogis(b_logit[[1]] + b_logit[[2]] * (x0 + dx))
  incl_local_x0 <- b_logit[[2]] * p_x0_logit * (1 - p_x0_logit)
  regra_b4 <- b_logit[[2]] / 4

  # Razão de chances (Exp(B)) para +1 unidade e para +dx unidades
  or_1 <- exp(b_logit[[2]])
  or_1_ic <- exp(b_logit[[2]] + c(-1, 1) * z_crit * se_logit[[2]])
  or_dx <- exp(dx * b_logit[[2]])

  # Previsões fora de [0, 1] pelo LPM na amostra observada
  p_hat_lpm <- stats::fitted(mod_lpm)
  n_fora_lpm <- sum(p_hat_lpm < 0 | p_hat_lpm > 1)

  # Grade suave para curvas (estende até x0 quando há extrapolação, ex.: Challenger a 31 °F)
  rx <- range(df_ind$x)
  margem <- 0.12 * diff(rx)
  if (!is.finite(margem) || margem == 0) margem <- 1
  x_inf_g <- min(rx[1] - margem, x0 - 0.03 * diff(rx))
  x_sup_g <- max(rx[2] + margem, x0 + 0.03 * diff(rx))
  grade_x <- seq(x_inf_g, x_sup_g, length.out = 250L)
  grade <- data.frame(
    x = grade_x,
    p_lpm = b_lpm[[1]] + b_lpm[[2]] * grade_x,
    p_logit = stats::plogis(b_logit[[1]] + b_logit[[2]] * grade_x),
    p_probit = stats::pnorm(b_probit[[1]] + b_probit[[2]] * grade_x),
    eta_lpm = b_lpm[[1]] + b_lpm[[2]] * grade_x,
    eta_logit = b_logit[[1]] + b_logit[[2]] * grade_x,
    eta_probit = b_probit[[1]] + b_probit[[2]] * grade_x
  )

  # Pseudo-R² de McFadden (Wooldridge, seção 17.1)
  ll_null <- as.numeric(stats::logLik(stats::glm(y ~ 1, family = stats::binomial(link = "logit"), data = df_ind)))
  ll_logit <- as.numeric(stats::logLik(mod_logit))
  ll_probit <- as.numeric(stats::logLik(mod_probit))
  mcfadden_logit <- 1 - ll_logit / ll_null
  mcfadden_probit <- 1 - ll_probit / ll_null

  razao_logit_probit <- if (abs(b_probit[[2]]) > 1e-10) b_logit[[2]] / b_probit[[2]] else NA_real_

  list(
    df = df,
    df_ind = df_ind,
    n = n_tot,
    x_bar = x_bar,
    x0 = x0,
    dx = dx,
    mod_lpm = mod_lpm,
    mod_logit = mod_logit,
    mod_probit = mod_probit,
    b_lpm = b_lpm,
    se_lpm_conv = se_lpm_conv,
    se_lpm_hc1 = se_lpm_hc1,
    b_logit = b_logit,
    se_logit = se_logit,
    b_probit = b_probit,
    se_probit = se_probit,
    pea_logit = pea_logit,
    ape_logit = ape_logit,
    pea_probit = pea_probit,
    ape_probit = ape_probit,
    x50_logit = x50_logit,
    p_x0_logit = p_x0_logit,
    p_x0_dx_logit = p_x0_dx_logit,
    delta_p_exato = p_x0_dx_logit - p_x0_logit,
    incl_local_x0 = incl_local_x0,
    regra_b4 = regra_b4,
    or_1 = or_1,
    or_1_ic = or_1_ic,
    or_dx = or_dx,
    n_fora_lpm = n_fora_lpm,
    mcfadden_logit = mcfadden_logit,
    mcfadden_probit = mcfadden_probit,
    razao_logit_probit = razao_logit_probit,
    grade = grade,
    z_crit = z_crit
  )
}

# Aba 2: Inferência, ajuste (deviance / G²) e classificação (ROC / AUC / Youden)

# Agresti & Finlay (2009), Tabela 15.3 (p. 489): Pena de morte na Flórida (n = 674)
# d = 1 réu branco (0 negro); v = 1 vítima branca (0 negra)
dados_pena_morte_af <- function() {
  data.frame(
    grupo = c("Branco / Branca", "Branco / Negra", "Negro / Branca", "Negro / Negra"),
    grupo_en = c("White / White", "White / Black", "Black / White", "Black / Black"),
    d = c(1L, 1L, 0L, 0L),
    v = c(1L, 0L, 1L, 0L),
    sim = c(53L, 0L, 11L, 4L),
    nao = c(414L, 16L, 37L, 139L)
  )
}

# McElreath (2020), Cap. 11.1.4 (p. 348): UCBadmit (6 departamentos × 2 gêneros, n = 4.526)
dados_ucbadmit <- function() {
  data.frame(
    dept = rep(c("A", "B", "C", "D", "E", "F"), each = 2L),
    genero = rep(c("male", "female"), times = 6L),
    homem = rep(c(1L, 0L), times = 6L),
    admit = c(512L, 89L, 353L, 17L, 120L, 202L, 138L, 131L, 53L, 94L, 22L, 24L),
    reject = c(313L, 19L, 207L, 8L, 205L, 391L, 279L, 244L, 138L, 299L, 351L, 317L),
    applications = c(825L, 108L, 560L, 25L, 325L, 593L, 417L, 375L, 191L, 393L, 373L, 341L)
  )
}

# Base latente reutilizável para logística múltipla
gerar_base_multipla_logit <- function(n_max = 500L, semente = 2026L) {
  withr::with_seed(semente, {
    list(
      z1 = stats::rnorm(n_max),
      u2 = stats::runif(n_max),
      uy = stats::runif(n_max)
    )
  })
}

# Simulação de regressão logística múltipla com 1 preditor contínuo e 1 binário
simular_logistica_multipla <- function(n = 300L, b0 = -0.8, b1 = 1.4, b2 = 1.6,
                                       semente = 2026L, base = NULL) {
  if (is.null(base)) base <- gerar_base_multipla_logit(n_max = max(500L, as.integer(n)), semente = semente)
  idx <- seq_len(as.integer(n))
  x1 <- 1.2 * base$z1[idx]
  x2 <- as.integer(base$u2[idx] < 0.5)
  p <- stats::plogis(b0 + b1 * x1 + b2 * x2)
  y <- as.integer(base$uy[idx] < p)
  data.frame(y = y, x1 = x1, x2 = x2, p_verd = p)
}

# Tabela de coeficientes no formato Agresti & Finlay (B, S.E., z, Wald, p, Exp(B), IC)
tabela_wald_glm <- function(mod, nivel = 0.95) {
  est <- stats::coef(summary(mod))
  z_crit <- stats::qnorm(1 - (1 - nivel) / 2)
  b <- est[, "Estimate"]
  se <- est[, "Std. Error"]
  z <- b / se
  wald <- z^2
  p_wald <- stats::pchisq(wald, df = 1, lower.tail = FALSE)
  data.frame(
    termo = rownames(est),
    b = unname(b),
    se = unname(se),
    z = unname(z),
    wald = unname(wald),
    p_wald = unname(p_wald),
    or = unname(exp(b)),
    ic_inf = unname(exp(b - z_crit * se)),
    ic_sup = unname(exp(b + z_crit * se)),
    stringsAsFactors = FALSE
  )
}

# Calcula curva de perfil de log-verossimilhança para um parâmetro focal vs. aproximação quadrática de Wald
perfil_ll_1d <- function(formula_red, data_df, termo_vals, offset_var = NULL) {
  purrr::map_dbl(termo_vals, \(val) {
    off <- val * data_df[[offset_var]]
    data_tmp <- data_df
    data_tmp$.off_prof <- off
    f_use <- stats::update(formula_red, . ~ . + offset(.off_prof))
    m <- suppressWarnings(stats::glm(f_use, family = stats::binomial(link = "logit"), data = data_tmp))
    as.numeric(stats::logLik(m))
  })
}

# Ajuste completo para Submodo A da Aba 2
ajustar_aba2_inferencia <- function(fonte = "pena_morte", nivel = 0.95,
                                    n_sim = 300L, b0 = -0.8, b1 = 1.4, b2 = 1.6,
                                    controlar_dept = TRUE, semente = 2026L, base_sim = NULL) {
  if (identical(fonte, "pena_morte")) {
    d <- dados_pena_morte_af()
    mod_null <- stats::glm(cbind(sim, nao) ~ 1, family = stats::binomial, data = d)
    mod_full <- stats::glm(cbind(sim, nao) ~ d + v, family = stats::binomial, data = d)
    mod_red_d <- stats::glm(cbind(sim, nao) ~ v, family = stats::binomial, data = d)
    lrt_global <- mod_null$deviance - mod_full$deviance
    gl_global <- mod_null$df.residual - mod_full$df.residual
    lrt_d <- mod_red_d$deviance - mod_full$deviance

    g2 <- mod_full$deviance
    gl_g2 <- mod_full$df.residual
    x2 <- sum(stats::residuals(mod_full, type = "pearson")^2)
    r_pad <- stats::rstandard(mod_full, type = "pearson")
    p_hat <- stats::fitted(mod_full)
    tab_obs <- data.frame(
      grupo = tr(d$grupo, d$grupo_en),
      d = d$d, v = d$v,
      sim = d$sim, nao = d$nao,
      total = d$sim + d$nao,
      p_obs = d$sim / (d$sim + d$nao),
      p_hat = p_hat,
      esp_sim = p_hat * (d$sim + d$nao),
      res_pad = unname(r_pad),
      stringsAsFactors = FALSE
    )

    # Perfil de log-verossimilhança para β_d (raça do réu)
    b_d <- stats::coef(mod_full)[["d"]]
    se_d <- stats::coef(summary(mod_full))["d", "Std. Error"]
    grade_b <- seq(b_d - 3.0 * se_d, b_d + 3.0 * se_d, length.out = 65L)
    ll_max <- as.numeric(stats::logLik(mod_full))
    ll_prof <- perfil_ll_1d(cbind(sim, nao) ~ v, d, grade_b, offset_var = "d")
    perfil_df <- data.frame(
      beta = grade_b,
      lrt_curva = 2 * (ll_max - ll_prof),
      wald_quad = ((grade_b - b_d) / se_d)^2
    )

    return(list(
      fonte = fonte,
      mod_full = mod_full,
      mod_null = mod_null,
      coefs = tabela_wald_glm(mod_full, nivel),
      lrt_global = lrt_global,
      gl_global = gl_global,
      p_lrt_global = stats::pchisq(lrt_global, df = gl_global, lower.tail = FALSE),
      termo_foco = "d",
      rotulo_foco = tr("réu branco, d", "white defendant, d"),
      lrt_foco = lrt_d,
      wald_foco = (b_d / se_d)^2,
      p_lrt_foco = stats::pchisq(lrt_d, df = 1, lower.tail = FALSE),
      p_wald_foco = stats::pchisq((b_d / se_d)^2, df = 1, lower.tail = FALSE),
      g2 = g2, gl_g2 = gl_g2, p_g2 = stats::pchisq(g2, df = gl_g2, lower.tail = FALSE),
      x2 = x2, p_x2 = stats::pchisq(x2, df = gl_g2, lower.tail = FALSE),
      mcfadden = 1 - ll_max / as.numeric(stats::logLik(mod_null)),
      tab_obs = tab_obs,
      perfil_df = perfil_df,
      b_foco = b_d,
      se_foco = se_d
    ))
  }

  if (identical(fonte, "ucbadmit")) {
    d <- dados_ucbadmit()
    mod_null <- stats::glm(cbind(admit, reject) ~ 1, family = stats::binomial, data = d)
    mod_agg <- stats::glm(cbind(admit, reject) ~ homem, family = stats::binomial, data = d)
    mod_dept <- stats::glm(cbind(admit, reject) ~ homem + dept, family = stats::binomial, data = d)
    mod_full <- if (controlar_dept) mod_dept else mod_agg
    mod_sem_homem <- if (controlar_dept) {
      stats::glm(cbind(admit, reject) ~ dept, family = stats::binomial, data = d)
    } else {
      mod_null
    }

    b_h <- stats::coef(mod_full)[["homem"]]
    se_h <- stats::coef(summary(mod_full))["homem", "Std. Error"]
    lrt_h <- mod_sem_homem$deviance - mod_full$deviance
    ll_max <- as.numeric(stats::logLik(mod_full))
    f_red <- if (controlar_dept) cbind(admit, reject) ~ dept else cbind(admit, reject) ~ 1
    grade_b <- seq(b_h - 3.2 * se_h, b_h + 3.2 * se_h, length.out = 65L)
    ll_prof <- perfil_ll_1d(f_red, d, grade_b, offset_var = "homem")

    d$p_obs <- d$admit / d$applications
    d$p_hat <- stats::fitted(mod_full)
    d$res_pad <- unname(stats::rstandard(mod_full, type = "pearson"))
    d$p_hat_agg <- stats::fitted(mod_agg)
    d$p_hat_dept <- stats::fitted(mod_dept)

    # Taxa marginal (p_hat ou observada)
    taxa_h <- sum(d$admit[d$homem == 1L]) / sum(d$applications[d$homem == 1L])
    taxa_m <- sum(d$admit[d$homem == 0L]) / sum(d$applications[d$homem == 0L])

    return(list(
      fonte = fonte,
      controlar_dept = controlar_dept,
      mod_full = mod_full,
      mod_null = mod_null,
      mod_agg = mod_agg,
      mod_dept = mod_dept,
      coefs = tabela_wald_glm(mod_full, nivel),
      lrt_global = mod_null$deviance - mod_full$deviance,
      gl_global = mod_null$df.residual - mod_full$df.residual,
      p_lrt_global = stats::pchisq(mod_null$deviance - mod_full$deviance,
                                   df = mod_null$df.residual - mod_full$df.residual,
                                   lower.tail = FALSE),
      termo_foco = "homem",
      rotulo_foco = tr("homem", "male"),
      lrt_foco = lrt_h,
      wald_foco = (b_h / se_h)^2,
      p_lrt_foco = stats::pchisq(lrt_h, df = 1, lower.tail = FALSE),
      p_wald_foco = stats::pchisq((b_h / se_h)^2, df = 1, lower.tail = FALSE),
      g2 = mod_full$deviance,
      gl_g2 = mod_full$df.residual,
      p_g2 = stats::pchisq(mod_full$deviance, df = mod_full$df.residual, lower.tail = FALSE),
      x2 = sum(stats::residuals(mod_full, type = "pearson")^2),
      p_x2 = stats::pchisq(sum(stats::residuals(mod_full, type = "pearson")^2),
                           df = mod_full$df.residual, lower.tail = FALSE),
      mcfadden = 1 - ll_max / as.numeric(stats::logLik(mod_null)),
      tab_obs = d,
      diff_bruta_pp = 100 * (taxa_h - taxa_m),
      perfil_df = data.frame(
        beta = grade_b,
        lrt_curva = 2 * (ll_max - ll_prof),
        wald_quad = ((grade_b - b_h) / se_h)^2
      ),
      b_foco = b_h,
      se_foco = se_h
    ))
  }

  # Simulação múltipla (x1 contínuo + x2 binário)
  d <- simular_logistica_multipla(n = n_sim, b0 = b0, b1 = b1, b2 = b2, semente = semente, base = base_sim)
  mod_null <- stats::glm(y ~ 1, family = stats::binomial, data = d)
  mod_full <- stats::glm(y ~ x1 + x2, family = stats::binomial, data = d)
  mod_red <- stats::glm(y ~ x2, family = stats::binomial, data = d)

  b_1 <- stats::coef(mod_full)[["x1"]]
  se_1 <- stats::coef(summary(mod_full))["x1", "Std. Error"]
  lrt_1 <- mod_red$deviance - mod_full$deviance
  ll_max <- as.numeric(stats::logLik(mod_full))
  grade_b <- seq(b_1 - 3.0 * se_1, b_1 + 3.0 * se_1, length.out = 65L)
  ll_prof <- perfil_ll_1d(y ~ x2, d, grade_b, offset_var = "x1")

  gx <- seq(min(d$x1), max(d$x1), length.out = 150L)
  curvas <- rbind(
    data.frame(x1 = gx, x2 = 0L, p_hat = stats::plogis(stats::coef(mod_full)[[1]] + stats::coef(mod_full)[[2]] * gx)),
    data.frame(x1 = gx, x2 = 1L, p_hat = stats::plogis(stats::coef(mod_full)[[1]] + stats::coef(mod_full)[[2]] * gx + stats::coef(mod_full)[[3]]))
  )
  curvas$diff_p <- stats::plogis(stats::coef(mod_full)[[1]] + stats::coef(mod_full)[[2]] * curvas$x1 + stats::coef(mod_full)[[3]]) -
    stats::plogis(stats::coef(mod_full)[[1]] + stats::coef(mod_full)[[2]] * curvas$x1)

  list(
    fonte = "simulacao",
    df = d,
    mod_full = mod_full,
    mod_null = mod_null,
    coefs = tabela_wald_glm(mod_full, nivel),
    lrt_global = mod_null$deviance - mod_full$deviance,
    gl_global = mod_null$df.residual - mod_full$df.residual,
    p_lrt_global = stats::pchisq(mod_null$deviance - mod_full$deviance,
                                 df = mod_null$df.residual - mod_full$df.residual,
                                 lower.tail = FALSE),
    termo_foco = "x1",
    rotulo_foco = "X₁",
    lrt_foco = lrt_1,
    wald_foco = (b_1 / se_1)^2,
    p_lrt_foco = stats::pchisq(lrt_1, df = 1, lower.tail = FALSE),
    p_wald_foco = stats::pchisq((b_1 / se_1)^2, df = 1, lower.tail = FALSE),
    g2 = mod_full$deviance,
    gl_g2 = mod_full$df.residual,
    p_g2 = NA_real_,
    x2 = NA_real_,
    p_x2 = NA_real_,
    mcfadden = 1 - ll_max / as.numeric(stats::logLik(mod_null)),
    curvas = curvas,
    perfil_df = data.frame(
      beta = grade_b,
      lrt_curva = 2 * (ll_max - ll_prof),
      wald_quad = ((grade_b - b_1) / se_1)^2
    ),
    b_foco = b_1,
    se_foco = se_1
  )
}

# Curva ROC, AUC por trapézios, índice J de Youden e matriz de confusão (linhas = previsto)
calcular_roc_classificacao <- function(y, p_hat, corte = 0.5) {
  y <- as.integer(y)
  n <- length(y)
  n_pos <- sum(y == 1L)
  n_neg <- sum(y == 0L)

  # Grade de limiares únicos com extremos para fechar (0,0) e (1,1) sem depender de dplyr
  limiares <- sort(unique(c(0, p_hat, 1)), decreasing = TRUE)
  taxas <- purrr::map(limiares, \(c_val) {
    prev <- as.integer(p_hat >= c_val)
    tp <- sum(prev == 1L & y == 1L)
    fp <- sum(prev == 1L & y == 0L)
    tpr <- if (n_pos > 0L) tp / n_pos else 0
    fpr <- if (n_neg > 0L) fp / n_neg else 0
    espec <- 1 - fpr
    data.frame(corte = c_val, tpr = tpr, fpr = fpr, espec = espec, youden = tpr + espec - 1)
  }) |> purrr::list_rbind()
  # Garantir pontos (0, 0) e (1, 1) ordenados por fpr crescente
  roc_df <- rbind(data.frame(corte = Inf, tpr = 0, fpr = 0, espec = 1, youden = 0), taxas)
  roc_df <- roc_df[order(roc_df$fpr, roc_df$tpr), ]
  auc <- sum(diff(roc_df$fpr) * (roc_df$tpr[-1L] + roc_df$tpr[-nrow(roc_df)]) / 2)

  # Limiar ótimo de Youden (Youden, 1950): ponto médio no degrau ótimo para estabilidade de arredondamento
  idx_y <- which.max(taxas$youden)
  c_hi <- taxas$corte[idx_y]
  abaixo <- p_hat[p_hat < c_hi]
  corte_youden <- if (length(abaixo) > 0L) 0.5 * (max(abaixo) + c_hi) else c_hi
  youden_max <- taxas$youden[idx_y]

  # Matriz de confusão no corte escolhido (linhas = previsto, colunas = real)
  prev_c <- as.integer(p_hat >= corte)
  vp <- sum(prev_c == 1L & y == 1L)
  fp <- sum(prev_c == 1L & y == 0L)
  fn <- sum(prev_c == 0L & y == 1L)
  vn <- sum(prev_c == 0L & y == 0L)

  acuracia <- (vp + vn) / n
  taxa_maj <- max(n_pos, n_neg) / n
  sens <- if (n_pos > 0L) vp / n_pos else NA_real_
  espec <- if (n_neg > 0L) vn / n_neg else NA_real_
  prec <- if ((vp + fp) > 0L) vp / (vp + fp) else NA_real_
  fpr_c <- if (n_neg > 0L) fp / n_neg else NA_real_
  acuracia_bal <- mean(c(sens, espec), na.rm = TRUE)

  list(
    roc_df = roc_df,
    auc = auc,
    corte = corte,
    corte_youden = corte_youden,
    youden_max = youden_max,
    youden_atual = sens + espec - 1,
    vp = vp, fp = fp, fn = fn, vn = vn,
    n = n, n_pos = n_pos, n_neg = n_neg,
    acuracia = acuracia,
    acuracia_bal = acuracia_bal,
    taxa_maj = taxa_maj,
    sens = sens,
    espec = espec,
    prec = prec,
    fpr_c = fpr_c,
    tpr_c = sens
  )
}

# Aba 3: Contagens — Poisson, offset, superdispersão e excesso de zeros

# Kline & Boyd (2010); McElreath (2020), Cap. 11.2.1 (n = 10 sociedades oceânicas)
dados_kline <- function() {
  data.frame(
    cultura = c("Malekula", "Tikopia", "Santa Cruz", "Yap", "Lau Fiji",
                "Trobriand", "Chuuk", "Manus", "Tonga", "Hawaii"),
    pop = c(1100, 1500, 3600, 4791, 7400, 8000, 9200, 13000, 17500, 275000),
    contato = c("low", "low", "low", "high", "high",
                "high", "high", "low", "high", "low"),
    contato_alto = c(0L, 0L, 0L, 1L, 1L, 1L, 1L, 0L, 1L, 0L),
    y = c(13L, 22L, 24L, 43L, 33L, 19L, 40L, 28L, 55L, 71L)
  )
}

# Simulação de manuscritos em mosteiros com exposição diferente (McElreath, seção 11.2.3)
simular_mosteiros <- function(semente = 2020L) {
  withr::with_seed(semente, {
    y_antigo <- stats::rpois(30L, lambda = 1.5)
    y_novo <- stats::rpois(4L, lambda = 0.5 * 7)
    data.frame(
      y = c(y_antigo, y_novo),
      dias = c(rep(1, 30L), rep(7, 4L)),
      log_dias = log(c(rep(1, 30L), rep(7, 4L))),
      x = c(rep(0L, 30L), rep(1L, 4L))
    )
  })
}

# Base latente reutilizável para contagens (inversa da FDA preserva unidades ao mover n, β₁, φ ou π)
gerar_base_contagens <- function(n_max = 500L, semente = 2026L) {
  withr::with_seed(semente, {
    list(
      z = stats::rnorm(n_max),
      uy = stats::runif(n_max, min = 1e-12, max = 1 - 1e-12),
      uz = stats::runif(n_max)
    )
  })
}

# Simulação de contagens sob 3 regimes: Poisson pura, Gama-Poisson (NB) e ZIP
simular_contagens <- function(regime = "poisson", n = 250L,
                              beta0 = 0.4, beta1 = 0.8,
                              phi = 1.5, pi_zero = 0.30, semente = 2026L, base = NULL) {
  if (is.null(base)) base <- gerar_base_contagens(n_max = max(500L, as.integer(n)), semente = semente)
  idx <- seq_len(as.integer(n))
  x <- 0.8 * base$z[idx]
  mu <- exp(beta0 + beta1 * x)
  uy <- base$uy[idx]
  if (identical(regime, "poisson")) {
    y <- stats::qpois(uy, lambda = mu)
  } else if (identical(regime, "nb")) {
    y <- stats::qnbinom(uy, size = phi, mu = mu)
  } else {
    estrutural <- as.integer(base$uz[idx] < pi_zero)
    y <- ifelse(estrutural == 1L, 0L, stats::qpois(uy, lambda = mu))
  }
  data.frame(x = x, y = as.integer(y), mu_verd = mu)
}

# Estimação da Binomial Negativa (Gama-Poisson) por máxima verossimilhança em R puro
ajustar_nb_mle <- function(y, x, log_offset = NULL) {
  if (is.null(log_offset)) log_offset <- rep(0, length(y))
  mod_p <- stats::glm(y ~ x + offset(log_offset), family = stats::poisson)
  b0 <- unname(stats::coef(mod_p))
  nll <- function(par) {
    eta <- par[1] + par[2] * x + log_offset
    mu <- pmin(exp(pmin(eta, 20)), 1e8)
    phi <- exp(pmin(pmax(par[3], -6), 10))
    -sum(stats::dnbinom(y, size = phi, mu = mu, log = TRUE))
  }
  opt <- tryCatch(
    stats::optim(c(b0[1], b0[2], log(2)), nll, method = "BFGS", hessian = TRUE),
    error = function(e) stats::optim(c(b0[1], b0[2], log(2)), nll, method = "Nelder-Mead", hessian = TRUE)
  )
  vc <- tryCatch(solve(opt$hessian), error = function(e) matrix(NA_real_, 3L, 3L))
  se <- sqrt(pmax(diag(vc), 0))
  list(
    b0 = opt$par[1], b1 = opt$par[2],
    phi = exp(pmin(pmax(opt$par[3], -6), 10)),
    se_b0 = se[1], se_b1 = se[2],
    ll = -opt$value,
    convergiu = (opt$convergence == 0L)
  )
}

# Estimação de Poisson inflacionada de zeros (ZIP) com p constante e log(lambda) = b0 + b1*x
ajustar_zip_mle <- function(y, x) {
  mod_p <- stats::glm(y ~ x, family = stats::poisson)
  b0 <- unname(stats::coef(mod_p))
  p_zero_init <- min(max(mean(y == 0L) * 0.5, 0.05), 0.7)
  nll <- function(par) {
    eta <- par[1] + par[2] * x
    lam <- pmin(exp(pmin(eta, 20)), 1e8)
    p_z <- stats::plogis(par[3])
    ll_y <- ifelse(
      y == 0L,
      log(pmax(p_z + (1 - p_z) * exp(-lam), 1e-300)),
      log(pmax(1 - p_z, 1e-300)) + stats::dpois(y, lambda = lam, log = TRUE)
    )
    -sum(ll_y)
  }
  opt <- tryCatch(
    stats::optim(c(b0[1], b0[2], stats::qlogis(p_zero_init)), nll, method = "BFGS", hessian = TRUE),
    error = function(e) stats::optim(c(b0[1], b0[2], stats::qlogis(p_zero_init)), nll, method = "Nelder-Mead", hessian = TRUE)
  )
  vc <- tryCatch(solve(opt$hessian), error = function(e) matrix(NA_real_, 3L, 3L))
  se <- sqrt(pmax(diag(vc), 0))
  list(
    b0 = opt$par[1], b1 = opt$par[2],
    p_zero = stats::plogis(opt$par[3]),
    se_b0 = se[1], se_b1 = se[2],
    ll = -opt$value,
    convergiu = (opt$convergence == 0L)
  )
}

# Ajuste comparativo completo da Aba 3
ajustar_aba3_poisson <- function(fonte = "simulacao", regime = "poisson",
                                 usar_offset = TRUE, n = 250L,
                                 beta0 = 0.4, beta1 = 0.8,
                                 phi = 1.5, pi_zero = 0.30, semente = 2026L, base_sim = NULL) {
  if (identical(fonte, "kline")) {
    d <- dados_kline()
    d$x <- as.numeric(scale(log(d$pop)))
    d$log_offset <- 0
    # Especificação com interação (McElreath, seção 11.2.1, m11.10: intercepto e inclinação por nível de contato)
    mod_p <- stats::glm(y ~ x * contato_alto, family = stats::poisson, data = d)
    mod_p_no_hawaii <- stats::glm(y ~ x * contato_alto, family = stats::poisson,
                                  data = d[d$cultura != "Hawaii", ])
    mu <- stats::fitted(mod_p)
    df_res <- mod_p$df.residual
    sigma2_hat <- sum((d$y - mu)^2 / mu) / df_res
    sigma_hat <- sqrt(sigma2_hat)
    tab_p <- stats::coef(summary(mod_p))
    coefs_df <- data.frame(
      termo = rownames(tab_p),
      est = unname(tab_p[, "Estimate"]),
      ep_mle = unname(tab_p[, "Std. Error"]),
      ep_qmle = unname(tab_p[, "Std. Error"] * sigma_hat),
      irr = unname(exp(tab_p[, "Estimate"])),
      pct_exato = unname(100 * (exp(tab_p[, "Estimate"]) - 1)),
      stringsAsFactors = FALSE
    )
    return(list(
      fonte = "kline",
      df = d,
      mod_p = mod_p,
      mod_p_no_hawaii = mod_p_no_hawaii,
      coefs_df = coefs_df,
      sigma2_hat = sigma2_hat,
      sigma_hat = sigma_hat,
      zeros_obs = sum(d$y == 0L),
      zeros_esp_pois = sum(exp(-mu)),
      media_y = mean(d$y),
      var_y = stats::var(d$y),
      razao_var_media = stats::var(d$y) / mean(d$y)
    ))
  }

  if (identical(fonte, "mosteiros")) {
    d <- simular_mosteiros(semente = 2020L)
    if (usar_offset) {
      mod_p <- stats::glm(y ~ x + offset(log_dias), family = stats::poisson, data = d)
      mu <- stats::fitted(mod_p)
    } else {
      mod_p <- stats::glm(y ~ x, family = stats::poisson, data = d)
      mu <- stats::fitted(mod_p)
    }
    b <- stats::coef(mod_p)
    se <- stats::coef(summary(mod_p))[, "Std. Error"]
    sigma2_hat <- sum((d$y - mu)^2 / mu) / mod_p$df.residual
    return(list(
      fonte = "mosteiros",
      usar_offset = usar_offset,
      df = d,
      mod_p = mod_p,
      b = b,
      se = se,
      taxa_antigo = exp(b[[1]]),
      taxa_novo = exp(b[[1]] + b[[2]]),
      irr_novo = exp(b[[2]]),
      sigma2_hat = sigma2_hat,
      sigma_hat = sqrt(sigma2_hat),
      zeros_obs = sum(d$y == 0L),
      zeros_esp_pois = sum(exp(-mu)),
      media_y = mean(d$y),
      var_y = stats::var(d$y),
      razao_var_media = stats::var(d$y) / mean(d$y)
    ))
  }

  # Simulação (Poisson, NB ou ZIP)
  d <- simular_contagens(regime = regime, n = n, beta0 = beta0, beta1 = beta1,
                         phi = phi, pi_zero = pi_zero, semente = semente, base = base_sim)
  mod_p <- stats::glm(y ~ x, family = stats::poisson, data = d)
  mu_p <- stats::fitted(mod_p)
  sigma2_hat <- sum((d$y - mu_p)^2 / mu_p) / mod_p$df.residual
  sigma_hat <- sqrt(sigma2_hat)

  tab_p <- stats::coef(summary(mod_p))
  nb_fit <- ajustar_nb_mle(d$y, d$x)
  zip_fit <- ajustar_zip_mle(d$y, d$x)

  mu_nb <- exp(nb_fit$b0 + nb_fit$b1 * d$x)
  zeros_esp_pois <- sum(exp(-mu_p))
  zeros_esp_nb <- sum(stats::dnbinom(0L, size = nb_fit$phi, mu = mu_nb))
  mu_zip <- exp(zip_fit$b0 + zip_fit$b1 * d$x)
  zeros_esp_zip <- sum(zip_fit$p_zero + (1 - zip_fit$p_zero) * exp(-mu_zip))

  # Distribuição de contagens observada vs. esperada (última classe k_max+ acumula a cauda k >= k_max)
  k_max <- min(max(d$y) + 1L, 15L)
  ks <- 0:k_max
  obs_k <- purrr::map_int(ks, \(k) if (k == k_max) sum(d$y >= k) else sum(d$y == k))
  esp_pois_k <- purrr::map_dbl(ks, \(k) {
    if (k == k_max) sum(stats::ppois(k - 1L, lambda = mu_p, lower.tail = FALSE))
    else sum(stats::dpois(k, lambda = mu_p))
  })
  esp_nb_k <- purrr::map_dbl(ks, \(k) {
    if (k == k_max) sum(stats::pnbinom(k - 1L, size = nb_fit$phi, mu = mu_nb, lower.tail = FALSE))
    else sum(stats::dnbinom(k, size = nb_fit$phi, mu = mu_nb))
  })
  esp_zip_k <- purrr::map_dbl(ks, \(k) {
    if (k == 0L) sum(zip_fit$p_zero + (1 - zip_fit$p_zero) * exp(-mu_zip))
    else if (k == k_max) sum((1 - zip_fit$p_zero) * stats::ppois(k - 1L, lambda = mu_zip, lower.tail = FALSE))
    else sum((1 - zip_fit$p_zero) * stats::dpois(k, lambda = mu_zip))
  })

  dist_df <- data.frame(
    k = ks,
    rotulo_k = ifelse(ks == k_max, paste0(k_max, "+"), as.character(ks)),
    obs = obs_k,
    poisson = esp_pois_k,
    nb = esp_nb_k,
    zip = esp_zip_k,
    stringsAsFactors = FALSE
  )

  list(
    fonte = "simulacao",
    regime = regime,
    df = d,
    mod_p = mod_p,
    tab_p = tab_p,
    nb_fit = nb_fit,
    zip_fit = zip_fit,
    sigma2_hat = sigma2_hat,
    sigma_hat = sigma_hat,
    zeros_obs = sum(d$y == 0L),
    zeros_esp_pois = zeros_esp_pois,
    zeros_esp_nb = zeros_esp_nb,
    zeros_esp_zip = zeros_esp_zip,
    media_y = mean(d$y),
    var_y = stats::var(d$y),
    razao_var_media = stats::var(d$y) / mean(d$y),
    dist_df = dist_df
  )
}

# Aba 4 (Para ir além): Família exponencial, IRLS passo a passo e separação

# Curvas das 3 funções de ligação binárias (logit, probit, cloglog)
curvas_ligacoes_bin <- function(alpha = 0, beta = 1.5) {
  grid_x <- seq(-3, 3, length.out = 200L)
  eta <- alpha + beta * grid_x
  data.frame(
    x = grid_x,
    eta = eta,
    logit = stats::plogis(eta),
    probit = stats::pnorm(eta),
    cloglog = 1 - exp(-exp(pmin(eta, 20)))
  )
}

# Simulação preditiva a priori na escala do desfecho (McElreath, Cap. 11)
simular_prior_predictive <- function(familia = "logit", sigma_a = 1.5, sigma_b = 0.5,
                                     n_sim = 2000L, semente = 2026L) {
  withr::with_seed(semente, {
    a <- stats::rnorm(n_sim, 0, sigma_a)
    b <- stats::rnorm(n_sim, 0, sigma_b)
    if (identical(familia, "logit")) {
      p0 <- stats::plogis(a)
      p1 <- stats::plogis(a + b)
      return(list(familia = "logit", p0 = p0, diff_abs = abs(p1 - p0)))
    }
    lam <- exp(pmin(a, 50))
    # Média da lognormal: E(λ) = exp(0 + σ²/2), o número que McElreath usa contra Normal(0, 10)
    list(familia = "poisson", lam = lam, frac_gt_100 = mean(lam > 100),
         media_teorica = exp(sigma_a^2 / 2))
  })
}

# Newton-Raphson / IRLS passo a passo para logística (Casella & Berger 12.3.2 e Misc. 12.6.4; Causal ML 32.3)
executar_irls_logit <- function(x, y, n_trials = NULL, b_init = c(0, 0), max_iter = 8L) {
  if (is.null(n_trials)) n_trials <- rep(1, length(y))
  X <- cbind(1, x)

  ll_fn <- function(b) {
    eta <- drop(X %*% b)
    p <- pmin(pmax(stats::plogis(eta), 1e-15), 1 - 1e-15)
    sum(y * log(p) + (n_trials - y) * log(1 - p))
  }

  # Vetor escore U(b) = Xᵀ(y − n·p), avaliado no próprio iterado b⁽ᵗ⁾
  escore_fn <- function(b) {
    p <- pmin(pmax(stats::plogis(drop(X %*% b)), 1e-12), 1 - 1e-12)
    drop(crossprod(X, y - n_trials * p))
  }

  passo <- function(estado, t) {
    b <- estado$b
    eta <- drop(X %*% b)
    p <- pmin(pmax(stats::plogis(eta), 1e-12), 1 - 1e-12)
    w <- n_trials * p * (1 - p)
    u <- escore_fn(b)
    info <- crossprod(X, X * w)
    step <- tryCatch(solve(info, u), error = function(e) c(0, 0))
    b_novo <- b + step
    list(
      b = b_novo,
      traj = c(estado$traj, list(data.frame(
        iter = t, alpha = b_novo[1], beta = b_novo[2],
        ll = ll_fn(b_novo), grad_norm = sqrt(sum(escore_fn(b_novo)^2))
      ))),
      pesos = c(estado$pesos, list(data.frame(iter = t - 1L, x = x, n = n_trials, p = p, w = w)))
    )
  }

  init_estado <- list(
    b = b_init,
    traj = list(data.frame(
      iter = 0L, alpha = b_init[1], beta = b_init[2],
      ll = ll_fn(b_init), grad_norm = sqrt(sum(escore_fn(b_init)^2))
    )),
    pesos = list()
  )
  final <- purrr::reduce(seq_len(max_iter), passo, .init = init_estado)
  traj_df <- purrr::list_rbind(final$traj)
  # Pesos no último passo
  eta_f <- drop(X %*% final$b)
  p_f <- pmin(pmax(stats::plogis(eta_f), 1e-12), 1 - 1e-12)
  pesos_all <- c(final$pesos, list(data.frame(iter = max_iter, x = x, n = n_trials, p = p_f, w = n_trials * p_f * (1 - p_f))))
  pesos_df <- purrr::list_rbind(pesos_all)

  # Grade 2D para contornos da log-verossimilhança
  a_vals <- traj_df$alpha
  b_vals <- traj_df$beta
  a_rng <- range(a_vals)
  b_rng <- range(b_vals)
  pa <- max(diff(a_rng) * 0.35, 1.2)
  pb <- max(diff(b_rng) * 0.35, 0.25)
  ga <- seq(a_rng[1] - pa, a_rng[2] + pa, length.out = 45L)
  gb <- seq(b_rng[1] - pb, b_rng[2] + pb, length.out = 45L)
  grid_ab <- expand.grid(alpha = ga, beta = gb)
  grid_ab$ll <- purrr::map2_dbl(grid_ab$alpha, grid_ab$beta, \(a, b) ll_fn(c(a, b)))

  list(traj = traj_df, pesos = pesos_df, contorno = grid_ab, ll_fn = ll_fn)
}

# Padronização de entradas segundo Gelman et al. (2013, seção 16.3, p. 415)
padronizar_gelman <- function(x) {
  vals <- unique(stats::na.omit(x))
  if (length(vals) == 2L) {
    xn <- as.numeric(x == max(vals))
    return(xn - mean(xn, na.rm = TRUE))
  }
  (x - mean(x, na.rm = TRUE)) / (2 * stats::sd(x, na.rm = TRUE))
}

# Cenário inspirado na eleição presidencial de 1964 (Gelman et al., 2013, Tabela 16.1, p. 413)
simular_separacao_gelman <- function(n = 400L, n_sucessos_black = 0L, semente = 1603L) {
  withr::with_seed(semente, {
    female <- stats::rbinom(n, 1L, 0.52)
    black <- stats::rbinom(n, 1L, 0.12)
    income <- sample(-2:2, size = n, replace = TRUE)
    prob_rep <- stats::plogis(-0.4 - 0.1 * female + 0.2 * income - 2.6 * black)
    vote_rep <- stats::rbinom(n, 1L, prob_rep)
    idx_black <- which(black == 1L)
    vote_rep[idx_black] <- 0L
    if (n_sucessos_black > 0L && length(idx_black) > 0L) {
      k <- min(as.integer(n_sucessos_black), length(idx_black))
      vote_rep[sample(idx_black, k)] <- 1L
    }
    data.frame(
      vote_rep = vote_rep,
      female = female,
      black = black,
      income = income,
      c_female = padronizar_gelman(female),
      c_black = padronizar_gelman(black),
      z_income = padronizar_gelman(income)
    )
  })
}

# Algoritmo EM/IWLS aproximado com priori t / Cauchy (Gelman et al., 2013, eqs. 16.7–16.11)
ajustar_bayes_cauchy <- function(X, y, prior_scale = 2.5, prior_scale_int = 10,
                                 prior_df = 1, max_iter = 60L, tol = 1e-6) {
  j_p <- ncol(X)
  s_prior <- c(prior_scale_int, rep(prior_scale, j_p - 1L))
  nu <- rep(prior_df, j_p)
  mu_prior <- rep(0, j_p)

  passo <- function(estado, i) {
    beta <- estado$beta
    sigma <- estado$sigma
    eta <- drop(X %*% beta)
    p <- pmin(pmax(stats::plogis(eta), 1e-10), 1 - 1e-10)
    w_lik <- p * (1 - p)
    z_pseudo <- eta + (y - p) / w_lik

    # Dados aumentados (eq. 16.7)
    X_aug <- rbind(X, diag(1, j_p))
    z_aug <- c(z_pseudo, mu_prior)
    w_aug <- c(w_lik, 1 / (sigma^2))

    XtWX <- crossprod(X_aug, X_aug * w_aug)
    XtWz <- crossprod(X_aug, z_aug * w_aug)
    v_beta <- solve(XtWX)
    beta_novo <- drop(v_beta %*% XtWz)

    # Passo M (eq. 16.11)
    sigma2_novo <- ((beta_novo - mu_prior)^2 + diag(v_beta) + nu * (s_prior^2)) / (1 + nu)
    sigma_novo <- sqrt(pmax(sigma2_novo, 1e-8))

    res <- list(beta = beta_novo, v_beta = v_beta, sigma = sigma_novo, iter = i)
    if (max(abs(beta_novo - beta)) < tol) purrr::done(res) else res
  }

  init <- list(beta = rep(0, j_p), v_beta = diag(s_prior^2, j_p), sigma = s_prior, iter = 0L)
  out <- purrr::reduce(seq_len(max_iter), passo, .init = init)
  se <- sqrt(pmax(diag(out$v_beta), 0))
  names(out$beta) <- colnames(X)
  names(se) <- colnames(X)
  list(beta = out$beta, se = se, v_beta = out$v_beta, iter = out$iter)
}

# Compara MLE (glm) vs. Cauchy(0, 2.5) e expõe o efeito Hauck-Donner (Wald vs. LRT)
comparar_separacao_glm <- function(df, prior_scale = 2.5) {
  mod_mle <- suppressWarnings(
    stats::glm(vote_rep ~ c_female + c_black + z_income, family = stats::binomial, data = df)
  )
  mod_sem_black <- stats::glm(vote_rep ~ c_female + z_income, family = stats::binomial, data = df)

  X <- stats::model.matrix(mod_mle)
  bayes <- ajustar_bayes_cauchy(X, df$vote_rep, prior_scale = prior_scale, prior_scale_int = 10, prior_df = 1)

  tab_mle <- stats::coef(summary(mod_mle))
  b_black_mle <- tab_mle["c_black", "Estimate"]
  se_black_mle <- tab_mle["c_black", "Std. Error"]
  wald_black <- (b_black_mle / se_black_mle)^2
  p_wald_black <- stats::pchisq(wald_black, df = 1, lower.tail = FALSE)
  lrt_black <- mod_sem_black$deviance - mod_mle$deviance
  p_lrt_black <- stats::pchisq(lrt_black, df = 1, lower.tail = FALSE)

  b_black_bayes <- bayes$beta[["c_black"]]
  se_black_bayes <- bayes$se[["c_black"]]

  rotulos_sep <- c(
    "(Intercept)" = tr("Intercepto", "Intercept"),
    "c_female" = tr("Mulher (centrada)", "Female (centered)"),
    "c_black" = tr("Negro (centrado)", "Black (centered)"),
    "z_income" = tr("Renda (DP = 0,5)", "Income (SD = 0.5)")
  )
  tabela <- data.frame(
    termo = colnames(X),
    rotulo = unname(rotulos_sep[colnames(X)]),
    mle_b = unname(tab_mle[, "Estimate"]),
    mle_se = unname(tab_mle[, "Std. Error"]),
    bayes_b = unname(bayes$beta),
    bayes_se = unname(bayes$se),
    stringsAsFactors = FALSE
  )

  list(
    df = df,
    n_black = sum(df$black == 1L),
    n_black_rep = sum(df$black == 1L & df$vote_rep == 1L),
    tabela = tabela,
    b_black_mle = b_black_mle,
    se_black_mle = se_black_mle,
    wald_black = wald_black,
    p_wald_black = p_wald_black,
    lrt_black = lrt_black,
    p_lrt_black = p_lrt_black,
    b_black_bayes = b_black_bayes,
    se_black_bayes = se_black_bayes,
    iter_bayes = bayes$iter
  )
}
