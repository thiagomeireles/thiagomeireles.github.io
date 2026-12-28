# =============================================================================
# Script:  test-series-temporais.R (testes do app Séries temporais e autocorrelação)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-28 (v0.3)
#
# Entrada:
#   - _app_scripts/apps/comum/utilitarios.R
#   - _app_scripts/apps/series-temporais/app.R
#   - _app_scripts/apps/series-temporais/modulos/*.R
# Saída:
#   - resultado dos testes no console (testthat)
#
# Uso: Rscript _app_scripts/testes/test-series-temporais.R [pt|en]
# =============================================================================

pacman::p_load(testthat, here, shiny, purrr, withr, yaml, htmltools)

args <- commandArgs(trailingOnly = TRUE)
idioma_teste <- if (length(args) > 0) args[1] else "pt"
Sys.setenv(APP_IDIOMA = idioma_teste)

pasta_app <- here::here("_app_scripts", "apps", "series-temporais")
modulos <- sort(list.files(file.path(pasta_app, "modulos"), pattern = "\\.R$", full.names = TRUE))
modulos <- c(modulos[basename(modulos) == "dados.R"], modulos[basename(modulos) != "dados.R"])
c(list.files(here::here("_app_scripts", "apps", "comum"), pattern = "\\.R$", full.names = TRUE), modulos) |>
  purrr::walk(source)

testthat::test_that("Aba 1: Tendências (linear, quadrática, exponencial), R² líquido, FDL e invariância de trajetória", {
  bz1 <- gerar_base_ts(220L, 2L, 2041L)
  df_60 <- simular_tendencia_sazonal(n = 60L, tipo_tend = "linear", beta_t = 0.08, amp_saz = 1.5, efeito_x = 0.4, base_z = bz1)
  df_120 <- simular_tendencia_sazonal(n = 120L, tipo_tend = "linear", beta_t = 0.08, amp_saz = 1.5, efeito_x = 0.4, base_z = bz1)
  testthat::expect_equal(df_60$y, df_120$y[1:60], tolerance = 1e-12)
  testthat::expect_equal(df_60$x, df_120$x[1:60], tolerance = 1e-12)

  df_t <- simular_tendencia_sazonal(n = 100L, tipo_tend = "linear", beta_t = 0.08, amp_saz = 1.5, efeito_x = 0.0, base_z = bz1)
  aj <- ajustar_tendencia_sazonal(df_t, "linear")
  testthat::expect_true(aj$ingenuo$r2 > 0.40)
  testthat::expect_true(aj$r2_detrend < 0.05)
  testthat::expect_true(aj$r2_det_tend < aj$tend$r2)
  testthat::expect_true(aj$p_saz < 0.001)

  # Tendência quadrática compartilhada: controlar só t linear (Modelo 2) mantém viés; t + t² (Modelo 3) remove
  df_q <- simular_tendencia_sazonal(n = 120L, tipo_tend = "quadratica", beta_t = 0.08, amp_saz = 1.5, efeito_x = 0.0, base_z = bz1)
  aj_q <- ajustar_tendencia_sazonal(df_q, "quadratica")
  testthat::expect_true(abs(aj_q$tend$beta_x) > 0.40)
  testthat::expect_true(abs(aj_q$completo$beta_x) < 0.15)
  testthat::expect_true(aj_q$r2_detrend < 0.05)

  # Tendência exponencial: Y > 0 e Modelo 3 em log(Y) recupera efeito verdadeiro
  df_e <- simular_tendencia_sazonal(n = 120L, tipo_tend = "exponencial", beta_t = 0.08, amp_saz = 1.5, efeito_x = 0.3, base_z = bz1)
  testthat::expect_true(all(df_e$y > 0))
  aj_e <- ajustar_tendencia_sazonal(df_e, "exponencial")
  testthat::expect_equal(aj_e$completo$beta_x, 0.3, tolerance = 0.08)
  # v0.3: Modelos 1 e 2 também em log(Y), na mesma escala de semielasticidade do Modelo 3
  testthat::expect_equal(aj_e$ingenuo$beta_x, unname(stats::coef(stats::lm(log(y) ~ x, data = df_e))[["x"]]), tolerance = 1e-10)
  testthat::expect_equal(aj_e$tend$beta_x, unname(stats::coef(stats::lm(log(y) ~ x + t, data = df_e))[["x"]]), tolerance = 1e-10)
  testthat::expect_true(abs(aj_e$ingenuo$beta_x) < 3)

  # v0.3: sem sazonalidade, a diferença entre os Modelos 2 e 3 na quadrática é só o t²
  df_q0 <- simular_tendencia_sazonal(n = 80L, tipo_tend = "quadratica", beta_t = 0.08, amp_saz = 0, efeito_x = 0.0, base_z = bz1)
  aj_q0 <- ajustar_tendencia_sazonal(df_q0, "quadratica")
  testthat::expect_true(abs(aj_q0$tend$beta_x) > 0.20)
  testthat::expect_true(abs(aj_q0$completo$beta_x) < 0.10)

  # FDL: reparametrização exata da LRP, quantil t de Student e estabilidade da amostra
  bz_fdl <- gerar_base_ts(220L, 2L, 2042L)
  fdl <- simular_fdl(n = 90L, q = 3L, delta0 = 0.8, rho_decai = 0.55, base_z = bz_fdl)
  testthat::expect_equal(sum(fdl$tabela_defasagens$delta_est), fdl$lrp_est, tolerance = 1e-11)
  testthat::expect_equal(sum(fdl$tabela_defasagens$delta_verd), fdl$lrp_verd, tolerance = 1e-12)
  testthat::expect_equal(fdl$t_crit, stats::qt(0.975, df = 90L - 5L), tolerance = 1e-12)
  testthat::expect_true(fdl$p_conj < 0.001)

  fdl0 <- simular_fdl(n = 60L, q = 0L, delta0 = 0.8, base_z = bz_fdl)
  testthat::expect_equal(fdl0$lrp_est, fdl0$impacto_est, tolerance = 1e-12)
  testthat::expect_equal(fdl0$lrp_ep, fdl0$impacto_ep, tolerance = 1e-12)
})

testthat::test_that("Aba 2: Estacionariedade em tendência vs. I(1), ACF/PACF, DF/ADF e regressão espúria matricial", {
  bz2 <- gerar_base_ts(250L, 1L, 2043L)
  rw <- simular_processo_ts(n = 150L, tipo = "rw", base_z = bz2)
  ap_rw <- calcular_acf_pacf(rw$y, lag_max = 12L)
  ap_diff <- calcular_acf_pacf(diff(rw$y), lag_max = 12L)
  testthat::expect_true(ap_rw$rho1_bruto > 0.80)
  testthat::expect_true(abs(ap_diff$rho1_bruto) < 0.30)

  # Processo estacionário em tendência (Experimente da Aba 2):
  # rho1 bruto alto, rho1 sem tendência baixo; ADF sem t falha e ADF com t rejeita I(1)
  ts_det <- simular_processo_ts(n = 120L, tipo = "trend_stat", param = 0.40, drift = 0.12, base_z = bz2)
  ap_ts <- calcular_acf_pacf(ts_det$y, lag_max = 12L)
  testthat::expect_true(ap_ts$rho1_bruto > 0.85)
  testthat::expect_true(ap_ts$rho1_det < 0.60)
  adf_sem_t <- testar_adf(ts_det$y, lags = 1L, com_tendencia = FALSE)
  adf_com_t <- testar_adf(ts_det$y, lags = 1L, com_tendencia = TRUE)
  testthat::expect_false(adf_sem_t$rejeita_5)
  testthat::expect_true(adf_com_t$rejeita_5)

  adf_df0 <- testar_adf(rw$y, lags = 0L, com_tendencia = FALSE)
  adf_diff <- testar_adf(diff(rw$y), lags = 1L, com_tendencia = FALSE)
  testthat::expect_equal(adf_df0$criticos[["5%"]], -2.86)
  testthat::expect_equal(adf_com_t$criticos[["5%"]], -3.41)
  testthat::expect_false(adf_df0$rejeita_5)
  testthat::expect_true(adf_diff$rejeita_5)

  # Invariância de trajetória ao estender n
  ar_80 <- simular_processo_ts(n = 80L, tipo = "ar1", param = 0.70, base_z = bz2)
  ar_140 <- simular_processo_ts(n = 140L, tipo = "ar1", param = 0.70, base_z = bz2)
  testthat::expect_equal(ar_80$y, ar_140$y[1:80], tolerance = 1e-12)

  # Regressão espúria matricial coincide exatamente com stats::lm() e preserva pares ao variar n
  besp <- gerar_base_espuria(200L, 120L, 2044L)
  esp_sem_t <- simular_regressao_espuria(n = 100L, n_rep = 120L, incluir_tend = FALSE, base_esp = besp)
  esp_com_t <- simular_regressao_espuria(n = 100L, n_rep = 120L, incluir_tend = TRUE, base_esp = besp)
  mod_chk1 <- stats::lm(esp_sem_t$y_ex ~ esp_sem_t$x_ex)
  mod_chk2 <- stats::lm(esp_com_t$y_ex ~ esp_com_t$x_ex + seq_along(esp_com_t$y_ex))
  testthat::expect_equal(esp_sem_t$df$abs_t[1L], abs(summary(mod_chk1)$coefficients[2L, "t value"]), tolerance = 1e-10)
  testthat::expect_equal(esp_com_t$df$abs_t[1L], abs(summary(mod_chk2)$coefficients[2L, "t value"]), tolerance = 1e-10)
  testthat::expect_true(esp_sem_t$taxa_rejeicao_nivel > 0.50)
  testthat::expect_true(esp_com_t$taxa_rejeicao_nivel > 0.45)
  testthat::expect_true(esp_sem_t$taxa_rejeicao_dif < 0.12)

  # v0.3: o ADF sem t no estacionário em tendência varia entre sementes (sem valor travado),
  # nunca rejeita I(1) sem t e sempre rejeita com t
  adf_sem <- purrr::map_dbl(2043:2048, \(s) {
    testar_adf(simular_processo_ts(120L, "trend_stat", 0.40, 0.12, base_z = gerar_base_ts(250L, 1L, s))$y, 1L, FALSE)$t_stat
  })
  adf_com <- purrr::map_dbl(2043:2048, \(s) {
    testar_adf(simular_processo_ts(120L, "trend_stat", 0.40, 0.12, base_z = gerar_base_ts(250L, 1L, s))$y, 1L, TRUE)$t_stat
  })
  testthat::expect_equal(length(unique(round(adf_sem, 6))), 6L)
  testthat::expect_true(all(adf_sem > -2.86))
  testthat::expect_true(all(adf_com < -3.41))
})

testthat::test_that("Aba 3: Três regimes de exogeneidade (estrita, feedback e y_{t-1}), FGLS, Newey-West e ARDL", {
  bz3 <- gerar_base_ts(250L, 2L, 2045L)

  # 1. Exogeneidade estrita: EP Newey-West > EP MQO convencional sob rho > 0 e rho_x > 0
  df_est <- simular_ar1_erros(n = 120L, beta1 = 1.5, rho_u = 0.80, rho_x = 0.80, regime = "estrita", base_z = bz3)
  mod_est <- stats::lm(y ~ x, data = df_est)
  diag_est <- diagnosticar_correlacao_serial(mod_est, lag_bg = 3L)
  testthat::expect_true(diag_est$dw < 1.0)
  testthat::expect_true(diag_est$p_gen < 0.001)
  testthat::expect_true(diag_est$p_bg < 0.001)
  testthat::expect_true(diag_est$p_bg_f < 0.001)
  testthat::expect_true(diag_est$lb_p < 0.001)

  nw_est <- estimar_newey_west(mod_est, g = 4L)
  ep_ols <- summary(mod_est)$coefficients["x", "Std. Error"]
  ep_nw <- nw_est$ep[nw_est$termo == "x"]
  testthat::expect_true(ep_nw > ep_ols)

  X_est <- stats::model.matrix(mod_est)
  pw_est <- estimar_fgls_ar1(df_est$y, X_est, metodo = "pw")
  co_est <- estimar_fgls_ar1(df_est$y, X_est, metodo = "co")
  testthat::expect_true(pw_est$rho > 0.55)
  testthat::expect_true(co_est$rho > 0.55)
  testthat::expect_true(pw_est$tabela$ep[2L] < ep_nw)

  # 2. Retroalimentação futura (eq. 12.35): MQO consistente perto de 1,50, enquanto PW e CO desviam
  df_fb <- simular_ar1_erros(n = 180L, beta1 = 1.5, rho_u = 0.80, rho_x = 0.80, regime = "feedback", base_z = bz3)
  mod_fb <- stats::lm(y ~ x, data = df_fb)
  X_fb <- stats::model.matrix(mod_fb)
  pw_fb <- estimar_fgls_ar1(df_fb$y, X_fb, metodo = "pw")
  co_fb <- estimar_fgls_ar1(df_fb$y, X_fb, metodo = "co")
  b_ols_fb <- unname(stats::coef(mod_fb)["x"])
  b_pw_fb <- pw_fb$tabela$estimativa[pw_fb$tabela$termo == "x"]
  b_co_fb <- co_fb$tabela$estimativa[co_fb$tabela$termo == "x"]
  testthat::expect_true(abs(b_ols_fb - 1.5) < 0.12)
  testthat::expect_true(abs(b_pw_fb - 1.5) > abs(b_ols_fb - 1.5) + 0.12)
  testthat::expect_true(abs(b_co_fb - 1.5) > abs(b_ols_fb - 1.5) + 0.12)

  # 3. y_{t-1} + erro AR(1) (eqs. 12.8–12.9): MQO curto enviesa beta1; ARDL completo recupera 1,50
  df_yl <- simular_ar1_erros(n = 160L, beta1 = 1.5, rho_u = 0.80, rho_x = 0.80, regime = "ylag_ar1", base_z = bz3)
  mod_curto <- stats::lm(y ~ y_lag + x, data = df_yl)
  mod_ardl <- stats::lm(y ~ y_lag + y_lag2 + x + x_lag, data = df_yl)
  b_curto <- unname(stats::coef(mod_curto)["x"])
  b_ardl <- unname(stats::coef(mod_ardl)["x"])
  testthat::expect_true(abs(b_curto - 1.5) > 0.20)
  testthat::expect_true(abs(b_ardl - 1.5) < 0.15)
})

testthat::test_that("Aba 4: Cointegração/DOLS/ECM, ARCH(1) estacionário e previsão recursiva vs. direta", {
  bz4 <- gerar_base_ts(280L, 2L, 2046L)
  coint_sim <- simular_cointegracao_ecm(n = 140L, cointegrada = TRUE, beta = 1.2, delta_ecm = -0.35, base_z = bz4)
  esp_sim <- simular_cointegracao_ecm(n = 140L, cointegrada = FALSE, base_z = bz4)
  testthat::expect_true(coint_sim$rejeita_eg)
  testthat::expect_equal(coint_sim$crit_eg[["5%"]], -3.34)
  testthat::expect_equal(coint_sim$beta_dols, 1.2, tolerance = 0.12)
  testthat::expect_true(coint_sim$delta_ecm_est < -0.15)
  testthat::expect_false(esp_sim$rejeita_eg)

  arch <- simular_arch1(n = 220L, alpha0 = 0.25, alpha1 = 0.75, base_z = bz4)
  testthat::expect_equal(arch$var_teorica, 1.0, tolerance = 1e-12)
  testthat::expect_true(abs(arch$df_acf$acf_u[1L]) < 0.22)
  testthat::expect_true(arch$df_acf$acf_u2[1L] > 0.20)
  testthat::expect_true(arch$p_alpha1 < 0.01)
  testthat::expect_true(arch$p_lm_arch < 0.01)

  prev <- simular_previsao_oos(n_treino = 100L, h = 12L, rho = 0.75, base_z = bz4)
  testthat::expect_equal(nrow(prev$teste), 12L)
  testthat::expect_equal(nrow(prev$metricas), 5L)
  testthat::expect_true(all(is.finite(prev$metricas$rmse)))
  testthat::expect_true(all(is.finite(prev$metricas$mae)))
  testthat::expect_true(prev$metricas$rmse[4L] < prev$metricas$rmse[1L])
  larg_ic <- prev$teste$ic_sup - prev$teste$ic_inf
  testthat::expect_true(larg_ic[12L] > larg_ic[1L])
  # v0.3: MAE dos primeiros passos (s ≤ 4) confere com o cálculo direto
  testthat::expect_equal(prev$h_curto, 4L)
  testthat::expect_equal(prev$metricas$mae_curto[4L], mean(abs(prev$teste$y_obs[1:4] - prev$teste$prev_ar[1:4])), tolerance = 1e-12)
  testthat::expect_equal(simular_previsao_oos(n_treino = 100L, h = 2L, base_z = bz4)$h_curto, 2L)

  # v0.3: em média, o AR(1) recursivo ganha do TSLM no primeiro passo (Monte Carlo com 60 sementes)
  erro_s1 <- purrr::map_dfr(1:60, \(s) {
    p <- simular_previsao_oos(n_treino = 120L, h = 4L, rho = 0.75, base_z = gerar_base_ts(280L, 1L, s))$teste
    data.frame(tslm = (p$y_obs[1L] - p$prev_tslm[1L])^2, ar = (p$y_obs[1L] - p$prev_ar[1L])^2)
  })
  testthat::expect_true(mean(erro_s1$ar) < mean(erro_s1$tslm))

  # v0.3: sob ARCH a banda i.i.d. da ACF de uₜ rejeita demais; a robusta fica perto de 5%
  fora <- purrr::map_dfr(1:150, \(s) {
    a <- simular_arch1(120L, 0.25, 0.85, base_z = gerar_base_ts(280L, 2L, s))$df_acf
    data.frame(iid = mean(abs(a$acf_u) > a$ic), rob = mean(abs(a$acf_u) > a$ic_rob))
  })
  testthat::expect_true(mean(fora$iid) > mean(fora$rob))
  testthat::expect_true(abs(mean(fora$rob) - 0.05) < 0.015)

  # v0.3: sob feedback o desvio do FGLS acompanha o sinal de ρ; o MQO fica em 1,50
  fb <- function(ru) purrr::map_dfr(1:40, \(s) {
    df <- simular_ar1_erros(200L, 1, 1.5, ru, 0.8, regime = "feedback", base_z = gerar_base_ts(250L, 2L, s))
    mod <- stats::lm(y ~ x, data = df)
    data.frame(ols = stats::coef(mod)[["x"]], pw = estimar_fgls_ar1(df$y, stats::model.matrix(mod), "pw")$tabela$estimativa[2L])
  })
  fb_neg <- fb(-0.8)
  fb_pos <- fb(0.8)
  testthat::expect_true(mean(fb_neg$pw) < 1.45)
  testthat::expect_true(mean(fb_pos$pw) > 1.60)
  testthat::expect_equal(mean(fb_neg$ols), 1.5, tolerance = 0.02)

  # v0.3: intervalo de previsão com Ω AR(1) no TSLM e incerteza de ρ̂ cobre perto de 95% mesmo com ρ = 0,9
  cobertura <- purrr::map_dbl(1:150, \(s) {
    p <- simular_previsao_oos(n_treino = 120L, h = 12L, rho = 0.9, base_z = gerar_base_ts(280L, 1L, s))$teste
    mean(p$y_obs >= p$ic_inf & p$y_obs <= p$ic_sup)
  })
  testthat::expect_true(mean(cobertura) > 0.91)

  # v0.3: Newey-West com g = 0 reduz-se ao sanduíche de White com correção n/(n − k)
  mod_w <- stats::lm(y ~ x, data = data.frame(x = bz4[1:80, 1L], y = bz4[1:80, 2L]))
  X_w <- stats::model.matrix(mod_w)
  pao <- solve(crossprod(X_w))
  v_white <- (80 / 78) * pao %*% crossprod(X_w * stats::resid(mod_w)) %*% pao
  testthat::expect_equal(estimar_newey_west(mod_w, g = 0L)$ep, unname(sqrt(diag(v_white))), tolerance = 1e-12)
})

testthat::test_that("testServer dos 4 módulos cobre submodos, regimes, tabelas e gráficos em claro e escuro", {
  modo_atual <- shiny::reactiveVal("light")
  modo_reativo <- shiny::reactive(modo_atual())

  shiny::testServer(mod_tendencia_fdl_server, args = list(modo = modo_reativo), {
    purrr::walk(c("linear", "quadratica", "exponencial"), \(tp) {
      session$setInputs(submodo = "tendencia", tipo_tend = tp, beta_t = 0.08, amp_saz = 1.5, efeito_x = 0.0, n = 80L)
      session$flushReact()
      testthat::expect_true(nzchar(output$vb1))
      testthat::expect_false(grepl("NA|NaN", output$tabela_resumo$html))
      testthat::expect_true(grepl("^data:image/png;base64,", output$grafico_principal$src))
    })
    session$setInputs(submodo = "fdl", q_lag = 3L, delta0 = 0.8, rho_decai = 0.55, rho_z = 0.70, n = 90L)
    session$elapse(250)
    session$flushReact()
    testthat::expect_true(nzchar(output$vb2))
    testthat::expect_false(grepl("NA|NaN", output$tabela_resumo$html))
    testthat::expect_true(grepl("^data:image/png;base64,", output$grafico_principal$src))
  })

  shiny::testServer(mod_estacionariedade_espuria_server, args = list(modo = modo_reativo), {
    purrr::walk(c("ar1", "ma1", "trend_stat", "rw", "rw_drift"), \(proc) {
      session$setInputs(submodo = "processo", tipo_proc = proc, param_proc = 0.65, drift = 0.12,
                        adf_lags = 1L, diferenciar = FALSE, adf_tend = TRUE, n = 120L,
                        drift_esp = 0.0, incluir_tend_esp = FALSE)
      session$flushReact()
      testthat::expect_true(nzchar(output$vb1))
      testthat::expect_true(grepl("^data:image/png;base64,", output$grafico_1$src))
      testthat::expect_true(grepl("^data:image/png;base64,", output$grafico_2$src))
    })
    session$setInputs(adf_lags = 0L, diferenciar = TRUE)
    session$flushReact()
    testthat::expect_true(grepl("DF", output$tit_vb2, fixed = TRUE))

    session$setInputs(submodo = "espuria", drift_esp = 0.05, incluir_tend_esp = TRUE)
    session$elapse(250)
    session$flushReact()
    testthat::expect_true(grepl("%", output$vb1, fixed = TRUE))
    testthat::expect_true(grepl("^data:image/png;base64,", output$grafico_1$src))
    testthat::expect_true(grepl("^data:image/png;base64,", output$grafico_2$src))
  })

  modo_atual("dark")

  shiny::testServer(mod_correlacao_serial_server, args = list(modo = modo_reativo), {
    purrr::walk(c("estrita", "feedback", "ylag_ar1"), \(reg) {
      session$setInputs(regime_exog = reg, rho_u = 0.75, rho_x = 0.80, g_nw = 4L, q_bg = 3L, n = 100L)
      session$flushReact()
      testthat::expect_true(nzchar(output$vb_dw))
      testthat::expect_false(grepl("NA|NaN", output$tabela_metodos$html))
      testthat::expect_true(grepl("^data:image/png;base64,", output$grafico_residuos$src))
    })
    testthat::expect_true(grepl("ARDL", output$tabela_metodos$html, fixed = TRUE))
    # v0.3: com yₜ₋₁, a linha da primeira diferença leva aviso de inconsistência
    testthat::expect_true(grepl(tr("inconsistente", "inconsistent"), output$tabela_metodos$html, fixed = TRUE))
    # v0.3: DW marcado como inválido sempre que falta exogeneidade estrita
    marca_dw <- tr("(inválido)", "(invalid)")
    session$setInputs(regime_exog = "feedback")
    session$flushReact()
    testthat::expect_true(grepl(marca_dw, output$vb_dw, fixed = TRUE))
    session$setInputs(regime_exog = "estrita")
    session$flushReact()
    testthat::expect_false(grepl(marca_dw, output$vb_dw, fixed = TRUE))
  })

  shiny::testServer(mod_alem_series_server, args = list(modo = modo_reativo), {
    purrr::walk(c("coint", "arch", "prev"), \(sm) {
      session$setInputs(submodo = sm, cointegrada = TRUE, delta_ecm = -0.35, alpha1 = 0.75,
                        h_prev = 12L, rho_prev = 0.75, n = 120L)
      session$flushReact()
      testthat::expect_true(nzchar(output$vb1))
      testthat::expect_false(grepl("NA|NaN", output$tabela_alem$html))
      testthat::expect_true(grepl("^data:image/png;base64,", output$grafico_alem$src))
    })
    testthat::expect_true(grepl("MAE (s ≤ 4)", output$tabela_alem$html, fixed = TRUE))
    session$setInputs(submodo = "coint", cointegrada = TRUE)
    session$flushReact()
    testthat::expect_true(grepl(tr("Inferência assintótica válida", "Valid asymptotic inference"), output$tabela_alem$html, fixed = TRUE))
    session$setInputs(submodo = "coint", cointegrada = FALSE)
    session$flushReact()
    testthat::expect_false(grepl("NA|NaN", output$tabela_alem$html))
    # v0.3: sem cointegração, a linha do DOLS deixa de prometer inferência válida
    testthat::expect_false(grepl(tr("Inferência assintótica válida", "Valid asymptotic inference"), output$tabela_alem$html, fixed = TRUE))
    testthat::expect_true(grepl(tr("β não existe", "there is no β"), output$tabela_alem$html, fixed = TRUE))
  })
})

testthat::test_that("Auditoria AST: whitelist do Dockerfile, ausência de laços proibidos e zero uso de 'chance'", {
  arqs <- list.files(pasta_app, pattern = "\\.R$", recursive = TRUE, full.names = TRUE)
  whitelist <- c("base", "stats", "utils", "graphics", "grDevices", "grid",
                 "shiny", "htmltools", "bslib", "ggplot2", "purrr", "scales", "withr", "yaml")
  proibidos_fn <- c("lapply", "sapply", "vapply", "apply", "mapply", "tapply", "Reduce", "Map", "Filter")

  pkgs_usados <- character(0)
  fns_proibidas <- character(0)
  lacos_proibidos <- character(0)

  purrr::walk(arqs, \(arq) {
    pd <- utils::getParseData(parse(arq, keep.source = TRUE))
    pkgs_usados <<- unique(c(pkgs_usados, pd$text[pd$token == "SYMBOL_PACKAGE"]))
    chamadas <- pd$text[pd$token == "SYMBOL_FUNCTION_CALL"]
    fns_proibidas <<- unique(c(fns_proibidas, intersect(chamadas, proibidos_fn)))
    lacos <- pd$text[pd$token %in% c("FOR", "WHILE", "REPEAT")]
    lacos_proibidos <<- unique(c(lacos_proibidos, lacos))

    linhas <- readLines(arq, encoding = "UTF-8", warn = FALSE)
    sem_coment <- sub("#.*$", "", linhas)
    testthat::expect_false(any(grepl("\\bchances?\\b", sem_coment, ignore.case = TRUE)))
  })

  testthat::expect_equal(setdiff(pkgs_usados, whitelist), character(0))
  testthat::expect_equal(fns_proibidas, character(0))
  testthat::expect_equal(lacos_proibidos, character(0))
})

testthat::test_that("app.R carrega sem erros e verifica integridade da UI por idioma", {
  withr::local_options(list(sass.cache = FALSE))
  amb <- new.env()
  withr::with_dir(pasta_app, {
    sys.source("app.R", envir = amb)
  })
  testthat::expect_true(inherits(amb$ui, "shiny.tag.list") || inherits(amb$ui, "bslib_page"))
  testthat::expect_true(is.function(amb$server))

  html_completo <- as.character(htmltools::renderTags(amb$ui)$html)
  # Remove os dois únicos campos intencionalmente no outro idioma (título da referência M&B e link de troca de idioma)
  html_limpo <- gsub("Estatística básica", "", html_completo, fixed = TRUE)
  html_limpo <- gsub("Abrir este app em português", "", html_limpo, fixed = TRUE)
  html_limpo <- gsub("Português", "", html_limpo, fixed = TRUE)

  marcadores_pt <- c(
    "Tendência", "sazonalidade", "Defasagens", "Períodos", "Nova série",
    "Estacionariedade", "Passeio aleatório", "Primeira diferença", "Incluir tendência",
    "Correlação serial", "Exogeneidade", "Retroalimentação", "Nova amostra",
    "Cointegração", "Previsão fora da amostra", "Velocidade de ajuste",
    "Cuidados", "Entenda", "Experimente", "Referências", "Outros temas"
  )
  contagem_pt <- sum(purrr::map_lgl(marcadores_pt, \(m) grepl(m, html_limpo, fixed = TRUE)))

  if (idioma_teste == "pt") {
    testthat::expect_gte(contagem_pt, 18L)
  } else {
    testthat::expect_equal(contagem_pt, 0L)
    testthat::expect_false(grepl("[áéíóúâêôãõçÁÉÍÓÚÂÊÔÃÕÇ]", html_limpo))
  }
})
