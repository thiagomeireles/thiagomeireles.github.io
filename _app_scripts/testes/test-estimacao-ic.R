# =============================================================================
# Script:  test-estimacao-ic.R (testes do app Estimação e intervalos de confiança)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-02
#
# Entrada:
#   - _app_scripts/apps/comum/utilitarios.R
#   - _app_scripts/apps/estimacao-ic/modulos/*.R
# Saída:
#   - resultado dos testes no console (testthat)
#
# Uso: Rscript _app_scripts/testes/test-estimacao-ic.R [pt|en]
# Fica fora da pasta do app porque montar_apps.R copia a pasta inteira para o Space.
# =============================================================================

pacman::p_load(testthat, here, shiny, purrr)

args <- commandArgs(trailingOnly = TRUE)
Sys.setenv(APP_IDIOMA = if (length(args) > 0) args[1] else "pt")

pasta_app <- here::here("_app_scripts", "apps", "estimacao-ic")
modulos <- sort(list.files(file.path(pasta_app, "modulos"), pattern = "\\.R$", full.names = TRUE))
modulos <- c(modulos[basename(modulos) == "dados.R"], modulos[basename(modulos) != "dados.R"])
c(list.files(here::here("_app_scripts", "apps", "comum"), pattern = "\\.R$", full.names = TRUE), modulos) |>
  purrr::walk(source)

testthat::test_that("funções puras de dados.R reproduzem os livros", {
  # Aba 1: fórmulas exatas sob normalidade e assimetria da exponencial
  withr::with_seed(101, {
    b_norm <- gerar_base_propriedades("normal", n_max = 40L, k_max = 1000L)
    av_n <- avaliar_propriedades(b_norm, n = 10L, sigma = 5, k_rep = 1000L, pop = "normal")
    testthat::expect_equal(av_n$are_teo, 2 / pi)
    testthat::expect_true(av_n$eqm_s2ot_teo < av_n$eqm_s2n_teo)
    testthat::expect_true(av_n$eqm_s2n_teo < av_n$eqm_s2_teo)

    b_lap <- gerar_base_propriedades("laplace", n_max = 40L, k_max = 1000L)
    av_l <- avaliar_propriedades(b_lap, n = 40L, sigma = 5, k_rep = 1000L, pop = "laplace")
    testthat::expect_gt(av_l$razao_var_loc, 1.3)

    b_exp <- gerar_base_propriedades("exponencial", n_max = 40L, k_max = 1000L)
    av_e <- avaliar_propriedades(b_exp, n = 30L, sigma = 5, k_rep = 1000L, pop = "exponencial")
    testthat::expect_lt(av_e$mediana_pop, av_e$mu)
    testthat::expect_lt(av_e$res_mediana["vies"], -1.0)
  })

  # Aba 2: Agresti e Finlay Ex. 5.5 (anorexia, n = 29) e subcobertura de Z + S
  an95 <- ic_anorexia_af(0.95)
  an99 <- ic_anorexia_af(0.99)
  testthat::expect_equal(an95$n, 29L)
  testthat::expect_equal(an95$gl, 28L)
  testthat::expect_equal(an95$xbar, 3.017241, tolerance = 1e-5)
  testthat::expect_equal(an95$s, 7.305921, tolerance = 1e-5)
  testthat::expect_equal(an95$t_crit, 2.048407, tolerance = 1e-5)
  testthat::expect_gt(an95$inf, 0)
  testthat::expect_lt(an99$inf, 0)

  mz <- withr::with_seed(42, sortear_amostras_media(60L, 100L))
  ic_t <- calcular_ics_media(mz, n = 5L, gama = 0.95, sigma = 5, metodo = "t_s")
  ic_zs <- calcular_ics_media(mz, n = 5L, gama = 0.95, sigma = 5, metodo = "z_s")
  testthat::expect_equal(ic_t$df$xbar, ic_zs$df$xbar)
  testthat::expect_equal(ic_t$cob_teo, 0.95)
  testthat::expect_equal(ic_zs$cob_teo, 2 * stats::pt(stats::qnorm(0.975), 4) - 1)
  testthat::expect_lt(ic_zs$larg_media, ic_t$larg_media)

  # Aba 3: cobertura exata e Agresti e Finlay Ex. 5.8 (y = 0, n = 20) e Ex. 5.1 (396/1200)
  cp25 <- cobertura_exata_prop(n = 25L, p_verd = 0.08, gama = 0.95)
  testthat::expect_false(cp25$regra_15)
  testthat::expect_lt(cp25$wald["cobertura"], 0.90)
  testthat::expect_gt(cp25$wilson["cobertura"], 0.94)
  testthat::expect_gte(cp25$clopper_pearson["cobertura"], 0.95)

  ex58 <- intervalos_amostra_prop(0L, 20L, 0.95)
  testthat::expect_equal(ex58$wald, c(0, 0))
  testthat::expect_equal(ex58$wilson, as.numeric(stats::prop.test(0, 20, correct = FALSE)$conf.int), tolerance = 1e-6)
  testthat::expect_equal(ex58$clopper_pearson, as.numeric(stats::binom.test(0, 20)$conf.int), tolerance = 1e-6)

  ex51 <- intervalos_amostra_prop(396L, 1200L, 0.95)
  testthat::expect_true(ex51$regra_15)
  testthat::expect_equal(ex51$wald, ex51$wilson, tolerance = 1e-3)

  # Aba 4: Casella e Berger Tabela 7.3.1 e Gelman et al. Tabela 2.1 (placenta previa)
  cb0 <- comparar_mle_bayes(n = 10L, y = 0L, alpha0 = 1, beta0 = 1, gama = 0.95)
  testthat::expect_equal(cb0$mle, 0)
  testthat::expect_equal(cb0$media_post, 1 / 12)
  testthat::expect_equal(cb0$mediana_post, 0.06106909, tolerance = 1e-6)
  testthat::expect_equal(cb0$ic_hpd[1], 0)
  testthat::expect_lt(cb0$ic_hpd[2] - cb0$ic_hpd[1], cb0$ic_central[2] - cb0$ic_central[1])

  pl_u <- comparar_mle_bayes(n = 980L, y = 437L, alpha0 = 1, beta0 = 1, gama = 0.95)
  testthat::expect_equal(round(pl_u$ic_central, 3), c(0.415, 0.477))
  pl_i <- comparar_mle_bayes(n = 980L, y = 437L, alpha0 = 97, beta0 = 103, gama = 0.95)
  testthat::expect_equal(round(pl_i$ic_central, 3), c(0.424, 0.481))
})

testthat::test_that("números citados nos textos (revisão v0.3) se reproduzem", {
  # Aba 2: cobertura de Z com S sob normalidade (87,8% em n = 5; 93,0% em n = 15)
  testthat::expect_equal(round(2 * stats::pt(stats::qnorm(0.975), 4) - 1, 3), 0.878)
  testthat::expect_equal(round(2 * stats::pt(stats::qnorm(0.975), 14) - 1, 3), 0.930)

  # Aba 3, Experimente: n = 25, p = 0,08, γ = 95%
  cp25 <- cobertura_exata_prop(n = 25L, p_verd = 0.08, gama = 0.95)
  testthat::expect_equal(round(unname(cp25$wald["cobertura"]), 3), 0.873)
  testthat::expect_equal(round(unname(cp25$wilson["cobertura"]), 3), 0.955)
  testthat::expect_equal(round(unname(cp25$agresti_coull["cobertura"]), 3), 0.955)
  testthat::expect_equal(round(unname(cp25$clopper_pearson["cobertura"]), 3), 0.988)

  # Ex. 5.1: os quatro métodos coincidem até a segunda casa decimal
  ex51 <- intervalos_amostra_prop(396L, 1200L, 0.95)
  metodos <- list(ex51$wald, ex51$wilson, ex51$agresti_coull, ex51$clopper_pearson)
  purrr::walk(metodos, \(m) testthat::expect_equal(round(m, 2), c(0.30, 0.36)))

  # Ex. 10.4.7 de Casella e Berger: Wald e Wald conservador saem de [0, 1] sem truncar
  cb1047 <- intervalos_amostra_prop(1L, 12L, 0.90)
  testthat::expect_lt(cb1047$wald[1], 0)
  testthat::expect_lt(cb1047$wald_cons[1], 0)

  # Wilson sem correção não mantém γ em todo p (n = 12, γ = 90%): mínimo perto de 0,80
  cv12 <- curva_cobertura_prop(12L, 0.90, n_pontos = 2000L)
  testthat::expect_lt(min(cv12$wilson), 0.85)
  testthat::expect_gte(min(cv12$clopper_pearson), 0.90)
})

testthat::test_that("mod_propriedades_server funciona nos três modelos e preserva base ao mudar σ", {
  shiny::testServer(mod_propriedades_server, args = list(modo = shiny::reactiveVal("light")), {
    session$setInputs(pop_est = "normal", n_est = 20, sigma_est = 5, k_est = 500, sortear = 0)
    session$elapse(300)
    m1 <- mat_base()
    testthat::expect_no_error(output$vb_ep_loc)
    testthat::expect_no_error(output$vb_are)
    testthat::expect_no_error(output$vb_eqm_var)
    testthat::expect_no_error(output$grafico_est)
    testthat::expect_no_error(output$tabela_est)

    session$setInputs(sigma_est = 10)
    session$elapse(300)
    testthat::expect_identical(mat_base(), m1)

    session$setInputs(pop_est = "laplace")
    session$elapse(300)
    testthat::expect_no_error(output$grafico_est)

    session$setInputs(pop_est = "exponencial")
    session$elapse(300)
    testthat::expect_no_error(output$grafico_est)
    testthat::expect_match(output$grafico_est$alt, tr("exponencial deslocada", "shifted exponential"), fixed = TRUE)
  })
})

testthat::test_that("mod_ic_media_server preserva as 100 amostras ao trocar método e γ", {
  shiny::testServer(mod_ic_media_server, args = list(modo = shiny::reactiveVal("dark")), {
    session$setInputs(n_ic = 15, gama_ic = 0.95, sigma_ic = 5, metodo_ic = "t_s", sortear = 0)
    session$elapse(300)
    xb1 <- ics()$df$xbar
    testthat::expect_no_error(output$vb_cob_obs)
    testthat::expect_no_error(output$grafico_ics)
    testthat::expect_no_error(output$resumo_anorexia)

    session$setInputs(metodo_ic = "z_s", gama_ic = 0.99)
    session$elapse(300)
    testthat::expect_equal(ics()$df$xbar, xb1)
    testthat::expect_no_error(output$grafico_ics)
    testthat::expect_no_error(output$resumo_anorexia)
  })
})

testthat::test_that("mod_ic_prop_server calcula cobertura, presets e valida entradas inválidas", {
  shiny::testServer(mod_ic_prop_server, args = list(modo = shiny::reactiveVal("light")), {
    session$setInputs(
      n_prop = 25, p_prop = 0.08, gama_prop = 0.95, mostrar_cp = TRUE,
      preset_prop = "af_5_8", y_obs = 0, n_obs = 20
    )
    session$elapse(250)
    testthat::expect_no_error(output$vb_wald)
    testthat::expect_no_error(output$vb_wilson)
    testthat::expect_no_error(output$grafico_prop)
    testthat::expect_no_error(output$tabela_prop)
    testthat::expect_no_error(output$tabela_amostra_obs)

    session$setInputs(y_obs = 25, n_obs = 20)
    testthat::expect_error(amostra_obs(), class = "shiny.silent.error")

    session$setInputs(y_obs = 396, n_obs = 1200)
    testthat::expect_no_error(output$tabela_amostra_obs)
  })
})

testthat::test_that("mod_alem_estimacao_server suporta presets extremos, n grande e validações", {
  shiny::testServer(mod_alem_estimacao_server, args = list(modo = shiny::reactiveVal("dark")), {
    session$setInputs(preset_bayes = "padrao", n_bayes = 20, y_bayes = 6, alpha0 = 1, beta0 = 1, gama_bayes = 0.95)
    testthat::expect_no_error(output$vb_centros)
    testthat::expect_no_error(output$vb_peso)
    testthat::expect_no_error(output$vb_post)
    testthat::expect_no_error(output$grafico_bayes_est)
    testthat::expect_no_error(output$tabela_bayes_est)

    session$setInputs(n_bayes = 980, y_bayes = 437, alpha0 = 97, beta0 = 103)
    testthat::expect_no_error(output$grafico_bayes_est)

    session$setInputs(n_bayes = 20, y_bayes = 0, alpha0 = 0.5, beta0 = 0.5)
    testthat::expect_no_error(output$grafico_bayes_est)

    session$setInputs(alpha0 = 0)
    testthat::expect_error(res(), class = "shiny.silent.error")
  })
})
