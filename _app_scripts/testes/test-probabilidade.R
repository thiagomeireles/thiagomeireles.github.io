# =============================================================================
# Script:  test-probabilidade.R (testes do app Distribuições normal e t)
# Autor:  Thiago Meireles
# Atualizado: 2026-11-30
#
# Entrada:
#   - _app_scripts/apps/comum/utilitarios.R
#   - _app_scripts/apps/probabilidade/modulos/*.R
# Saída:
#   - resultado dos testes no console (testthat)
#
# Uso: Rscript _app_scripts/testes/test-probabilidade.R [pt|en]
# Fica fora da pasta do app porque montar_apps.R copia a pasta inteira para o Space.
# =============================================================================

pacman::p_load(testthat, here, shiny, purrr)

args <- commandArgs(trailingOnly = TRUE)
Sys.setenv(APP_IDIOMA = if (length(args) > 0) args[1] else "pt")

pasta_app <- here::here("_app_scripts", "apps", "probabilidade")
modulos <- sort(list.files(file.path(pasta_app, "modulos"), pattern = "\\.R$", full.names = TRUE))
modulos <- c(modulos[basename(modulos) == "dados.R"], modulos[basename(modulos) != "dados.R"])
c(list.files(here::here("_app_scripts", "apps", "comum"), pattern = "\\.R$", full.names = TRUE), modulos) |>
  purrr::walk(source)

testthat::test_that("funções puras de dados.R", {
  testthat::expect_equal(acum_dist(1.96, "z", 5), stats::pnorm(1.96))
  testthat::expect_equal(quant_dist(0.975, "t", 3), stats::qt(0.975, 3))
  testthat::expect_equal(dens_dist(100, "normal_geral", 5, mu = 100, sigma = 15), stats::dnorm(100, 100, 15))

  iv_bi <- intervalos_area("bicaudal", 130, NA, centro = 100)
  testthat::expect_equal(prob_area(iv_bi, "normal_geral", 5, mu = 100, sigma = 15), 2 * stats::pnorm(-2))

  testthat::expect_match(texto_momentos("t", 1), "Cauchy")
  testthat::expect_match(texto_momentos("t", 2), "∞")
  testthat::expect_match(texto_momentos("t", 5), "Var\\(T\\)")

  # Histograma recortado usa o total de amostras no denominador (não infla as barras)
  vals <- c(rep(0, 800), rep(10, 200))
  barras <- histograma_recortado(vals, lim = 6, classes = 12)
  largura <- barras$sup[1] - barras$inf[1]
  testthat::expect_equal(sum(barras$densidade) * largura, 0.8)

  s_norm <- simular_pivote_t(5, 200, "normal")
  testthat::expect_length(s_norm$t, 200)
  testthat::expect_true(all(is.finite(s_norm$t)))

  s_exp <- simular_pivote_t(4, 200, "exponencial")
  testthat::expect_length(s_exp$t, 200)
  testthat::expect_true(all(is.finite(s_exp$t)))
})

testthat::test_that("mod_normal_server: Z, normal geral, t e validações", {
  shiny::testServer(mod_normal_server, args = list(modo = shiny::reactiveVal("light")), {
    session$setInputs(dist = "z", mu = 100, sigma = 15, gl = 5, comparar = TRUE, tipo = "inferior", a = 1.96, b = -1.96, nivel = 95)
    testthat::expect_equal(parametros()$prob, stats::pnorm(1.96), tolerance = 1e-6)
    testthat::expect_no_error(output$prob)
    testthat::expect_no_error(output$critico)
    testthat::expect_no_error(output$terceiro)
    testthat::expect_no_error(output$grafico)

    session$setInputs(dist = "normal_geral")
    session$flushReact()
    session$setInputs(a = 129.4, b = 70.6, tipo = "superior")
    testthat::expect_equal(parametros()$prob, 1 - stats::pnorm(1.96), tolerance = 1e-4)

    session$setInputs(mu = 120, sigma = 10)
    session$flushReact()
    session$setInputs(a = 139.6, b = 100.4)
    testthat::expect_equal(parametros()$prob, 1 - stats::pnorm(1.96), tolerance = 1e-4)

    session$setInputs(sigma = 0)
    testthat::expect_error(parametros(), class = "shiny.silent.error")

    session$setInputs(dist = "t", gl = 1, tipo = "bicaudal", a = 1.96)
    testthat::expect_no_error(output$grafico)
    session$setInputs(gl = 30)
    testthat::expect_equal(parametros()$prob, 2 * stats::pt(-1.96, 30), tolerance = 1e-6)
  })
})

testthat::test_that("mod_origem_t_server: normal e exponencial, claro e escuro", {
  shiny::testServer(mod_origem_t_server, args = list(modo = shiny::reactiveVal("dark")), {
    session$setInputs(pop = "normal", n = 4, k_rep = 500, sortear = 0)
    session$elapse(300)
    testthat::expect_equal(nu(), 3L)
    testthat::expect_no_error(output$cob_z)
    testthat::expect_no_error(output$cob_t)
    testthat::expect_no_error(output$corr_zs)
    testthat::expect_no_error(output$grafico_hist)
    testthat::expect_no_error(output$grafico_disp)

    session$setInputs(pop = "exponencial", n = 5, sortear = 1)
    session$elapse(300)
    testthat::expect_equal(nu(), 4L)
    testthat::expect_no_error(output$grafico_hist)
    testthat::expect_no_error(output$grafico_disp)
  })
})

testthat::test_that("v0.6: janela do histograma e rótulos plotmath", {
  # O recorte de T vai até ±6 e o gráfico mostra a mesma janela
  barras <- histograma_recortado(c(-5.5, 5.5, 0), lim = 6, classes = 12)
  testthat::expect_equal(range(c(barras$inf, barras$sup)), c(-6, 6))
  testthat::expect_equal(sum(barras$densidade > 0), 3)

  shiny::testServer(mod_origem_t_server, args = list(modo = shiny::reactiveVal("light")), {
    session$setInputs(pop = "exponencial", n = 4, k_rep = 1000, sortear = 0)
    session$elapse(300)
    testthat::expect_no_error(output$grafico_hist)
    testthat::expect_no_error(output$grafico_disp)
  })
})
