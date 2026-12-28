# =============================================================================
# Script:  test-series-temporais.R (testes do app Séries temporais e autocorrelação)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-28 (v0.1)
#
# Entrada:
#   - _app_scripts/apps/comum/utilitarios.R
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

testthat::test_that("Aba 1: Tendência, sazonalidade e FDL reparametrizada são exatos", {
  df_t <- simular_tendencia_sazonal(n = 80L, tipo_tend = "linear", beta_t = 0.08, amp_saz = 1.5, efeito_x = 0.0)
  aj <- ajustar_tendencia_sazonal(df_t)
  testthat::expect_true(aj$ingenuo$r2 > aj$r2_detrend)
  testthat::expect_true(aj$p_saz < 0.01)

  df_q <- simular_tendencia_sazonal(n = 80L, tipo_tend = "quadratica", beta_t = 0.08, amp_saz = 1.5, efeito_x = 0.5)
  aj_q <- ajustar_tendencia_sazonal(df_q)
  testthat::expect_true(is.finite(aj_q$r2_detrend))
  df_e <- simular_tendencia_sazonal(n = 80L, tipo_tend = "exponencial", beta_t = 0.08, amp_saz = 1.5, efeito_x = 0.0)
  aj_e <- ajustar_tendencia_sazonal(df_e)
  testthat::expect_true(is.finite(aj_e$completo$beta_x))

  fdl <- simular_fdl(n = 90L, q = 3L, delta0 = 0.8, rho_decai = 0.55)
  testthat::expect_equal(sum(fdl$tabela_defasagens$delta_est), fdl$lrp_est, tolerance = 1e-11)
  testthat::expect_equal(sum(fdl$tabela_defasagens$delta_verd), fdl$lrp_verd, tolerance = 1e-12)
  testthat::expect_equal(nrow(fdl$tabela_defasagens), 4L)

  fdl0 <- simular_fdl(n = 60L, q = 0L, delta0 = 0.8)
  testthat::expect_equal(fdl0$lrp_est, fdl0$impacto_est, tolerance = 1e-12)
})

testthat::test_that("Aba 2: ACF/PACF, ADF e regressão espúria funcionam corretamente", {
  rw <- simular_processo_ts(n = 150L, tipo = "rw")
  ap_rw <- calcular_acf_pacf(rw$y, lag_max = 12L)
  ap_diff <- calcular_acf_pacf(diff(rw$y), lag_max = 12L)
  testthat::expect_true(ap_rw$rho1_bruto > 0.85)
  testthat::expect_true(abs(ap_diff$rho1_bruto) < 0.35)

  adf_rw <- testar_adf(rw$y, lags = 1L, com_tendencia = FALSE)
  adf_diff <- testar_adf(diff(rw$y), lags = 1L, com_tendencia = FALSE)
  adf_tend <- testar_adf(rw$y, lags = 0L, com_tendencia = TRUE)
  testthat::expect_false(adf_rw$rejeita_5)
  testthat::expect_true(adf_diff$rejeita_5)
  testthat::expect_equal(adf_tend$criticos[["5%"]], -3.41)

  ar1 <- simular_processo_ts(n = 120L, tipo = "ar1", param = 0.70)
  ma1 <- simular_processo_ts(n = 120L, tipo = "ma1", param = 0.60)
  rwd <- simular_processo_ts(n = 120L, tipo = "rw_drift", drift = 0.15)
  testthat::expect_equal(nrow(ar1), 120L)
  testthat::expect_equal(nrow(ma1), 120L)
  testthat::expect_true(mean(diff(rwd$y)) > 0)

  esp <- simular_regressao_espuria(n = 100L, n_rep = 120L)
  testthat::expect_true(esp$taxa_rejeicao_nivel > 0.45)
  testthat::expect_true(esp$taxa_rejeicao_dif < 0.15)
})

testthat::test_that("Aba 3: Diagnóstico de correlação serial, Newey-West e FGLS são consistentes", {
  df_s <- simular_ar1_erros(n = 120L, beta1 = 1.5, rho_u = 0.75, rho_x = 0.80, incluir_ylag = FALSE)
  mod <- stats::lm(y ~ x, data = df_s)
  diag <- diagnosticar_correlacao_serial(mod, lag_bg = 3L)

  testthat::expect_true(diag$dw < 1.0)
  testthat::expect_true(diag$p_gen < 0.001)
  testthat::expect_true(diag$p_bg < 0.001)
  testthat::expect_true(diag$lb_p < 0.001)

  nw <- estimar_newey_west(mod, g = 4L)
  nw0 <- estimar_newey_west(mod, g = 0L)
  ep_ols <- summary(mod)$coefficients["x", "Std. Error"]
  ep_nw <- nw$ep[nw$termo == "x"]
  testthat::expect_true(ep_nw > ep_ols)
  testthat::expect_true(all(is.finite(nw0$ep)))

  X <- stats::model.matrix(mod)
  pw <- estimar_fgls_ar1(df_s$y, X, metodo = "pw")
  co <- estimar_fgls_ar1(df_s$y, X, metodo = "co")
  testthat::expect_true(pw$rho > 0.5)
  testthat::expect_true(co$rho > 0.5)

  df_ylag <- simular_ar1_erros(n = 120L, rho_u = 0.75, incluir_ylag = TRUE)
  testthat::expect_true("y_lag" %in% names(df_ylag))
})

testthat::test_that("Aba 4: Cointegração, ARCH(1) e previsão fora da amostra", {
  coint_sim <- simular_cointegracao_ecm(n = 140L, cointegrada = TRUE, beta = 1.2, delta_ecm = -0.35)
  esp_sim <- simular_cointegracao_ecm(n = 140L, cointegrada = FALSE)
  testthat::expect_true(coint_sim$t_eg < coint_sim$crit_eg[["5%"]])
  testthat::expect_true(coint_sim$delta_ecm_est < -0.1)
  testthat::expect_false(esp_sim$rejeita_eg)

  arch <- simular_arch1(n = 220L, alpha0 = 0.25, alpha1 = 0.75)
  testthat::expect_true(abs(arch$df_acf$acf_u[1L]) < 0.20)
  testthat::expect_true(arch$df_acf$acf_u2[1L] > 0.20)
  testthat::expect_true(arch$p_alpha1 < 0.01)

  prev <- simular_previsao_oos(n_treino = 80L, h = 12L, rho = 0.75)
  testthat::expect_equal(nrow(prev$teste), 12L)
  testthat::expect_true(prev$metricas$rmse[3L] < prev$metricas$rmse[1L])
})

testthat::test_that("testServer dos 4 módulos roda sem erros nem avisos nos modos claro e escuro", {
  modo_atual <- shiny::reactiveVal("light")
  modo_fixo <- shiny::reactive(modo_atual())

  shiny::testServer(mod_tendencia_fdl_server, args = list(modo = modo_fixo), {
    session$setInputs(submodo = "tendencia", tipo_tend = "linear", beta_t = 0.08, amp_saz = 1.5, efeito_x = 0.0, n = 80L)
    session$flushReact()
    testthat::expect_true(nzchar(output$vb1))
    testthat::expect_true(grepl("^data:image/png;base64,", output$grafico_principal$src))
    session$setInputs(submodo = "fdl", q_lag = 3L, delta0 = 0.8, rho_decai = 0.55, rho_z = 0.70)
    session$flushReact()
    testthat::expect_true(nzchar(output$vb2))
    testthat::expect_true(grepl("^data:image/png;base64,", output$grafico_principal$src))
  })

  shiny::testServer(mod_estacionariedade_espuria_server, args = list(modo = modo_fixo), {
    session$setInputs(submodo = "processo", tipo_proc = "rw", param_proc = 0.75, drift = 0.12, diferenciar = FALSE, adf_tend = FALSE, n = 120L, drift_esp = 0.0)
    session$flushReact()
    testthat::expect_true(nzchar(output$vb1))
    testthat::expect_true(grepl("^data:image/png;base64,", output$grafico_1$src))
    testthat::expect_true(grepl("^data:image/png;base64,", output$grafico_2$src))
    session$setInputs(submodo = "espuria", drift_esp = 0.0)
    session$flushReact()
    testthat::expect_true(grepl("%", output$vb1, fixed = TRUE))
    testthat::expect_true(grepl("^data:image/png;base64,", output$grafico_1$src))
    testthat::expect_true(grepl("^data:image/png;base64,", output$grafico_2$src))
  })

  shiny::testServer(mod_correlacao_serial_server, args = list(modo = modo_fixo), {
    session$setInputs(rho_u = 0.70, rho_x = 0.80, g_nw = 4L, q_bg = 3L, incluir_ylag = FALSE, n = 100L)
    session$flushReact()
    testthat::expect_true(nzchar(output$vb_dw))
    testthat::expect_true(nzchar(output$tabela_metodos$html))
    testthat::expect_true(grepl("^data:image/png;base64,", output$grafico_residuos$src))
  })

  modo_atual("dark")
  shiny::testServer(mod_alem_series_server, args = list(modo = modo_fixo), {
    session$setInputs(submodo = "coint", cointegrada = TRUE, delta_ecm = -0.35, alpha1 = 0.75, h_prev = 12L, rho_prev = 0.75, n = 120L)
    session$flushReact()
    testthat::expect_true(nzchar(output$vb1))
    testthat::expect_true(grepl("^data:image/png;base64,", output$grafico_alem$src))
    session$setInputs(submodo = "arch")
    session$flushReact()
    testthat::expect_true(nzchar(output$vb2))
    testthat::expect_true(grepl("^data:image/png;base64,", output$grafico_alem$src))
    session$setInputs(submodo = "prev")
    session$flushReact()
    testthat::expect_true(nzchar(output$vb3))
    testthat::expect_true(grepl("^data:image/png;base64,", output$grafico_alem$src))
  })
})

testthat::test_that("Auditoria AST de pacotes respeita a whitelist do Dockerfile", {
  arqs <- list.files(pasta_app, pattern = "\\.R$", recursive = TRUE, full.names = TRUE)
  whitelist <- c("base", "stats", "utils", "graphics", "grDevices", "grid",
                 "shiny", "htmltools", "bslib", "ggplot2", "purrr", "scales", "withr", "yaml")

  pkgs_usados <- purrr::map(arqs, \(arq) {
    pd <- utils::getParseData(parse(arq, keep.source = TRUE))
    idx <- which(pd$token == "SYMBOL_PACKAGE")
    pd$text[idx]
  }) |> unlist() |> unique()

  fora <- setdiff(pkgs_usados, whitelist)
  testthat::expect_equal(fora, character(0))
})

if (idioma_teste == "en") {
  testthat::test_that("UI em inglês não vaza português", {
    html_ui <- as.character(htmltools::renderTags(
      bslib::page_navbar(
        bslib::nav_panel("a", mod_tendencia_fdl_ui("a")),
        bslib::nav_panel("b", mod_estacionariedade_espuria_ui("b")),
        bslib::nav_panel("c", mod_correlacao_serial_ui("c")),
        bslib::nav_panel("d", mod_alem_series_ui("d"))
      )
    )$html)
    testthat::expect_false(grepl("[áéíóúâêôãõçÁÉÍÓÚÂÊÔÃÕÇ]", html_ui))
  })
}

testthat::test_that("app.R carrega sem erros", {
  amb <- new.env()
  withr::with_dir(pasta_app, {
    sys.source("app.R", envir = amb)
  })
  testthat::expect_true(inherits(amb$ui, "shiny.tag.list") || inherits(amb$ui, "bslib_page"))
  testthat::expect_true(is.function(amb$server))
})
