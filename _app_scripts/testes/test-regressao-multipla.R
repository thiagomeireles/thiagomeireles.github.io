# =============================================================================
# Script:  test-regressao-multipla.R (testes do app Regressão linear múltipla)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-18
#
# Entrada:
#   - _app_scripts/apps/comum/utilitarios.R
#   - _app_scripts/apps/regressao-multipla/modulos/*.R
# Saída:
#   - resultado dos testes no console (testthat)
#
# Uso: Rscript _app_scripts/testes/test-regressao-multipla.R [pt|en]
# =============================================================================

pacman::p_load(testthat, here, shiny, purrr, withr, yaml, htmltools)

args <- commandArgs(trailingOnly = TRUE)
idioma_teste <- if (length(args) > 0) args[1] else "pt"
Sys.setenv(APP_IDIOMA = idioma_teste)

pasta_app <- here::here("_app_scripts", "apps", "regressao-multipla")
modulos <- sort(list.files(file.path(pasta_app, "modulos"), pattern = "\\.R$", full.names = TRUE))
modulos <- c(modulos[basename(modulos) == "dados.R"], modulos[basename(modulos) != "dados.R"])
c(list.files(here::here("_app_scripts", "apps", "comum"), pattern = "\\.R$", full.names = TRUE), modulos) |>
  purrr::walk(source)

testthat::test_that("Aba 1: Frisch-Waugh-Lovell e identidade OVB são exatos", {
  df <- simular_fwl(n = 120L, rho = 0.65, beta1 = 1.2, beta2 = 1.5, sigma = 1.1)
  r <- calcular_fwl_ovb(df)

  testthat::expect_equal(r$n, 120L)
  testthat::expect_equal(r$beta1_fwl, r$beta1_hat, tolerance = 1e-12)
  testthat::expect_equal(r$beta1_hat + r$vies_ovb, r$beta1_til, tolerance = 1e-12)
  testthat::expect_true(r$r2_longo >= r$r2_curto)
  testthat::expect_equal(sign(r$r_parcial_yx1), sign(r$beta1_hat))
})

testthat::test_that("Aba 2: Teste F em SSR e R² coincidem e reparametrização iguala F = t²", {
  df <- simular_inferencia_k(n = 80L, beta1 = 0.8, beta2 = 0.7, beta3 = 0.0, beta4 = 0.0, rho_12 = 0.90)
  r_conj <- calcular_teste_f_restricao(df, excluidas = c("x1", "x2"), testar_igualdade = FALSE)
  testthat::expect_equal(r_conj$f_ssr, r_conj$f_r2, tolerance = 1e-11)
  testthat::expect_equal(r_conj$q, 2L)
  testthat::expect_equal(r_conj$df_ur, 75L)

  r_eq <- calcular_teste_f_restricao(df, testar_igualdade = TRUE)
  testthat::expect_equal(r_eq$f_ssr, r_eq$f_r2, tolerance = 1e-11)
  testthat::expect_equal(r_eq$t_theta^2, r_eq$f_ssr, tolerance = 1e-11)
})

testthat::test_that("Aba 3: VIF, influência e centragem em quadrática/interação", {
  df_base <- simular_vif_diag(n = 60L, rho_12 = 0.90, incluir_inf = FALSE)
  r_base <- calcular_vif_e_diag(df_base)
  testthat::expect_true(all(r_base$vifs$vif[1:2] > 3.5))
  testthat::expect_equal(sum(r_base$diag$h_ii), r_base$p, tolerance = 1e-10)

  df_inf <- simular_vif_diag(n = 60L, rho_12 = 0.85, x_inf = 4.5, y_inf = -5.0, incluir_inf = TRUE)
  r_inf <- calcular_vif_e_diag(df_inf)
  testthat::expect_true(r_inf$diag$cook_d[60L] > r_inf$cook_corte)

  q_raw <- ajustar_quad_interacao(centrar = FALSE)
  q_cen <- ajustar_quad_interacao(centrar = TRUE)
  testthat::expect_equal(q_raw$r2, q_cen$r2, tolerance = 1e-12)
  testthat::expect_equal(q_raw$tabela$estimativa[5L], q_cen$tabela$estimativa[5L], tolerance = 1e-12)
  testthat::expect_true(q_cen$tabela$vif[2L] < q_raw$tabela$vif[2L])
})

testthat::test_that("Aba 4: Chow, HC0-HC3, mau controle/colisor e Ridge", {
  rc <- simular_chow_dummies(n_g = 60L, diff_int = 1.5, diff_inc = 0.8)
  testthat::expect_true(rc$p_chow < 0.01)

  rh <- simular_hc_multipla(n = 120L, hetero = 2.0)
  testthat::expect_true(all(c("MQO", "HC0", "HC1", "HC2", "HC3") %in% names(rh$tabela)))
  testthat::expect_true(all(rh$tabela$HC3 >= rh$tabela$HC0))

  d_bom <- simular_mau_controle(tipo = "bom")
  testthat::expect_true(abs(d_bom$com_ctrl - 1.0) < abs(d_bom$sem_ctrl - 1.0))

  d_mau <- simular_mau_controle(tipo = "mau_pos_trat")
  testthat::expect_true(abs(d_mau$com_ctrl - 1.0) > abs(d_mau$sem_ctrl - 1.0))

  d_col <- simular_mau_controle(tipo = "colisor")
  testthat::expect_true(abs(d_col$com_ctrl - 1.0) > abs(d_col$sem_ctrl - 1.0))

  rr0 <- simular_selecao_ridge(lambda = 0)
  rr10 <- simular_selecao_ridge(lambda = 15)
  testthat::expect_equal(rr0$ridge, rr0$mqo, tolerance = 1e-10)
  testthat::expect_true(sum(rr10$ridge^2) < sum(rr10$mqo^2))
})

testthat::test_that("Módulos Shiny rodam sem erro via testServer (claro e escuro)", {
  modo_rv <- shiny::reactiveVal("light")

  shiny::testServer(mod_parcial_fw_server, args = list(modo = modo_rv), {
    session$setInputs(cenario = "espuria", n = 100L, rho = 0.78, beta1 = 0.0, beta2 = 1.8, sigma = 1.0)
    session$flushReact()
    Sys.sleep(0.25)
    session$flushReact()
    testthat::expect_true(nzchar(output$vb_longo))
    session$setInputs(cenario = "ovb_pos", beta1 = 1.9)
    session$flushReact()
    session$elapse(300)
    session$flushReact()
    testthat::expect_true(grepl("alterados|modified", output$nota_cenario, ignore.case = TRUE))
    modo_rv("dark")
    session$flushReact()
    testthat::expect_true(!is.null(output$grafico_fwl))
  })

  shiny::testServer(mod_inferencia_conjunta_server, args = list(modo = modo_rv), {
    session$setInputs(n = 80L, rho_12 = 0.90, beta1 = 0.8, beta2 = 0.7, beta3 = 0.0, tipo_teste = "conjunta_12", alpha = "0.05")
    session$flushReact()
    session$elapse(300)
    session$flushReact()
    testthat::expect_true(nzchar(output$vb_f))

    session$setInputs(tipo_teste = "igualdade_12", alpha = "0.01")
    session$flushReact()
    session$elapse(300)
    session$flushReact()
    testthat::expect_true(grepl("99%", as.character(output$tabela_inf$html)))
  })

  shiny::testServer(mod_multicolinearidade_diag_server, args = list(modo = modo_rv), {
    session$setInputs(submodo = "vif", n = 60L, rho_12 = 0.88, incluir_inf = FALSE, x_inf = 3.5, y_inf = 0.0, b2_quad = -0.7, b3_int = 0.6, centrar = FALSE)
    session$flushReact()
    session$elapse(300)
    session$flushReact()
    testthat::expect_true(nzchar(output$vb_vif))

    session$setInputs(submodo = "influencia", incluir_inf = TRUE, x_inf = 4.5, y_inf = -4.0)
    session$flushReact()
    session$elapse(300)
    session$flushReact()
    testthat::expect_true(!is.null(output$grafico_diag))

    session$setInputs(submodo = "nao_linear", centrar = TRUE)
    session$flushReact()
    session$elapse(300)
    session$flushReact()
    testthat::expect_true(grepl("u1", as.character(output$tabela_diag$html)))
  })

  shiny::testServer(mod_alem_multipla_server, args = list(modo = modo_rv), {
    session$setInputs(topico = "chow", diff_int = 1.5, diff_inc = 0.8, hetero = 1.5, tipo_dag = "colisor", lambda = 8.0)
    session$flushReact()
    session$elapse(300)
    session$flushReact()
    testthat::expect_true(!is.null(output$grafico_alem))

    purrr::walk(c("hc", "dag", "ridge"), \(tp) {
      session$setInputs(topico = tp)
      session$flushReact()
      session$elapse(300)
      session$flushReact()
      testthat::expect_true(!is.null(output$grafico_alem))
    })
  })
})

if (identical(idioma_teste, "en")) {
  testthat::test_that("UI em inglês não vaza caracteres acentuados do português", {
    html_ui <- as.character(shiny::tagList(
      mod_parcial_fw_ui("a"),
      mod_inferencia_conjunta_ui("b"),
      mod_multicolinearidade_diag_ui("c"),
      mod_alem_multipla_ui("d")
    ))
    testthat::expect_false(grepl("[áàâãéêíóôõúçÁÀÂÃÉÊÍÓÔÕÚÇ]", html_ui))
  })
}
