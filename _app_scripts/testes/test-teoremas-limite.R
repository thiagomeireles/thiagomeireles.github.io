# =============================================================================
# Script:  test-teoremas-limite.R (testes do app Teoremas limite)
# Autor:  Thiago Meireles
# Atualizado: 2026-11-30
#
# Entrada:
#   - _app_scripts/apps/comum/utilitarios.R
#   - _app_scripts/apps/teoremas-limite/modulos/*.R
# Saída:
#   - resultado dos testes no console (testthat)
#
# Uso: Rscript _app_scripts/testes/test-teoremas-limite.R [pt|en]
# Fica fora da pasta do app porque montar_apps.R copia a pasta inteira para o Space.
# =============================================================================

pacman::p_load(testthat, here, shiny, purrr)

args <- commandArgs(trailingOnly = TRUE)
Sys.setenv(APP_IDIOMA = if (length(args) > 0) args[1] else "pt")

pasta_app <- here::here("_app_scripts", "apps", "teoremas-limite")
modulos <- sort(list.files(file.path(pasta_app, "modulos"), pattern = "\\.R$", full.names = TRUE))
modulos <- c(modulos[basename(modulos) == "dados.R"], modulos[basename(modulos) != "dados.R"])
c(list.files(here::here("_app_scripts", "apps", "comum"), pattern = "\\.R$", full.names = TRUE), modulos) |>
  purrr::walk(source)

luminancia <- function(hex) {
  v <- grDevices::col2rgb(hex)[, 1] / 255
  v <- ifelse(v <= 0.03928, v / 12.92, ((v + 0.055) / 1.055)^2.4)
  sum(c(0.2126, 0.7152, 0.0722) * v)
}
contraste <- function(a, b) {
  l <- sort(c(luminancia(a), luminancia(b)), decreasing = TRUE)
  (l[1] + 0.05) / (l[2] + 0.05)
}

testthat::test_that("funções puras de dados.R", {
  testthat::expect_equal(pontos_grafico(100, FALSE)[c(1, length(pontos_grafico(100, FALSE)))], c(1, 100))
  testthat::expect_false(anyDuplicated(pontos_grafico(10000, TRUE)) > 0)
  d <- densidade_em_janela(stats::rcauchy(1000), 4, "g")
  testthat::expect_equal(range(d$x), c(-4, 4))
  testthat::expect_true(all(d$y >= 0))
  testthat::expect_gte(contraste(cor_mediana("light"), "#ffffff"), 3)
  testthat::expect_gte(contraste(cor_mediana("dark"), "#212529"), 3)
})

testthat::test_that("LGN: escala e faixa não ressorteiam; sliders estendem as mesmas trajetórias", {
  shiny::testServer(mod_lgn_server, args = list(modo = shiny::reactiveVal("light")), {
    session$setInputs(experimento = "moeda", n_max = 2000, trajetorias = 5, escala_log = TRUE, faixa = TRUE, sortear = 0)
    session$elapse(300)
    a <- sorteios()$medias_lista
    session$setInputs(n_max = 5000, trajetorias = 8)
    session$elapse(300)
    b <- sorteios()$medias_lista
    testthat::expect_identical(a[[3]], b[[3]][1:2000])
    session$setInputs(escala_log = FALSE, faixa = FALSE)
    testthat::expect_identical(b, sorteios()$medias_lista)
    testthat::expect_no_error(output$grafico)
  })
})

testthat::test_that("TCL: população fixa ao mudar n; n = 1 renderiza", {
  shiny::testServer(mod_tcl_server, args = list(modo = shiny::reactiveVal("dark")), {
    session$setInputs(populacao = "lognormal", n = 5, k = 1000, sortear = 0)
    session$elapse(300)
    p <- pop_amostra()$valores
    session$setInputs(n = 1)
    session$elapse(300)
    testthat::expect_identical(p, pop_amostra()$valores)
    testthat::expect_equal(sorteio()$n, 1L)
    testthat::expect_no_error(output$grafico_medias)
  })
})

testthat::test_that("Além: referência n = 5 fixa ao mudar n_comp; regime ressorteia", {
  shiny::testServer(mod_alem_limites_server, args = list(modo = shiny::reactiveVal("light")), {
    session$setInputs(regime = "cauchy", n_max = 1500, n_comp = 50, sortear = 0)
    session$elapse(300)
    r5 <- dist_sim()$medias_n5
    x <- x_base()
    session$setInputs(n_comp = 200, n_max = 3000)
    session$elapse(300)
    testthat::expect_identical(r5, dist_sim()$medias_n5)
    testthat::expect_identical(x, x_base())
    testthat::expect_equal(dist_sim()$n_comp, 200L)
    testthat::expect_no_error(output$grafico_traj)
    testthat::expect_no_error(output$grafico_dist)
    session$setInputs(regime = "t2")
    testthat::expect_false(identical(r5, dist_sim()$medias_n5))
  })
})
