# =============================================================================
# Script:  test-logistica-glm.R (testes do app Regressão logística, Poisson e GLMs)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-18
#
# Entrada:
#   - _app_scripts/apps/comum/utilitarios.R
#   - _app_scripts/apps/logistica-glm/modulos/*.R
# Saída:
#   - resultado dos testes no console (testthat)
#
# Uso: Rscript _app_scripts/testes/test-logistica-glm.R [pt|en]
# =============================================================================

pacman::p_load(testthat, here, shiny, purrr, withr, yaml, htmltools, ggplot2)

args <- commandArgs(trailingOnly = TRUE)
idioma_teste <- if (length(args) > 0) args[1] else "pt"
Sys.setenv(APP_IDIOMA = idioma_teste)

pasta_app <- here::here("_app_scripts", "apps", "logistica-glm")
modulos <- sort(list.files(file.path(pasta_app, "modulos"), pattern = "\\.R$", full.names = TRUE))
modulos <- c(modulos[basename(modulos) == "dados.R"], modulos[basename(modulos) != "dados.R"])
c(list.files(here::here("_app_scripts", "apps", "comum"), pattern = "\\.R$", full.names = TRUE), modulos) |>
  purrr::walk(source)

testthat::test_that("Aba 1: Cartão de crédito (A&F Tab. 15.1) e Challenger (C&B Tab. 12.3.1)", {
  rc <- ajustar_binaria_comp(dados_cartao_af(), x0 = 25, dx = 1)
  testthat::expect_equal(rc$n, 100L)
  testthat::expect_equal(round(rc$b_logit[[1]], 4), -3.5179)
  testthat::expect_equal(round(rc$b_logit[[2]], 4), 0.1054)
  testthat::expect_equal(round(rc$se_logit[[2]], 4), 0.0262)
  testthat::expect_equal(round(rc$or_1, 3), 1.111)
  testthat::expect_equal(round(rc$or_1_ic, 3), c(1.056, 1.170))
  testthat::expect_equal(round(rc$x50_logit, 1), 33.4)
  testthat::expect_equal(round(rc$regra_b4, 3), 0.026)
  testthat::expect_equal(rc$n_fora_lpm, 1L)
  testthat::expect_true(rc$razao_logit_probit > 1.5 && rc$razao_logit_probit < 1.8)
  testthat::expect_equal(round(-2 * as.numeric(stats::logLik(rc$mod_logit)), 2), 97.23)

  ch <- ajustar_binaria_comp(dados_challenger_cb(), x0 = 65, dx = 1)
  testthat::expect_equal(ch$n, 23L)
  testthat::expect_equal(round(ch$b_logit[[1]], 3), 15.043)
  testthat::expect_equal(round(ch$b_logit[[2]], 3), -0.232)
  p31 <- stats::plogis(ch$b_logit[[1]] + ch$b_logit[[2]] * 31)
  testthat::expect_equal(round(p31, 4), 0.9996)
})

testthat::test_that("Aba 2: Pena de morte (A&F Tab. 15.3), UCBadmit e ROC/Youden", {
  pm <- ajustar_aba2_inferencia("pena_morte")
  testthat::expect_equal(round(pm$coefs$b, 3), c(-3.596, -0.868, 2.404))
  testthat::expect_equal(round(pm$coefs$wald, 2), c(50.33, 5.59, 16.03))
  testthat::expect_equal(round(pm$coefs$or[2:3], 3), c(0.420, 11.072))
  testthat::expect_equal(round(pm$g2, 3), 0.380)
  testthat::expect_equal(round(pm$x2, 3), 0.198)
  testthat::expect_equal(pm$gl_g2, 1L)
  testthat::expect_equal(round(pm$p_g2, 3), 0.538)

  ucb_agg <- ajustar_aba2_inferencia("ucbadmit", controlar_dept = FALSE)
  ucb_dep <- ajustar_aba2_inferencia("ucbadmit", controlar_dept = TRUE)
  testthat::expect_true(ucb_agg$b_foco > 0.5)
  testthat::expect_true(ucb_dep$b_foco < 0)
  testthat::expect_equal(round(ucb_agg$diff_bruta_pp, 1), 14.2)

  di <- expandir_binaria(dados_cartao_af())
  m_c <- stats::glm(y ~ x, family = stats::binomial, data = di)
  rr <- calcular_roc_classificacao(di$y, stats::fitted(m_c), corte = 0.5)
  testthat::expect_true(rr$auc > 0.7 && rr$auc < 0.85)
  testthat::expect_equal(rr$vp + rr$fn + rr$fp + rr$vn, 100L)
  testthat::expect_equal(rr$youden_atual, rr$sens + rr$espec - 1, tolerance = 1e-12)
  testthat::expect_true(rr$youden_max >= rr$youden_atual - 1e-12)
})

testthat::test_that("Aba 3: Kline, Mosteiros (offset), NB e ZIP", {
  kl <- ajustar_aba3_poisson("kline")
  testthat::expect_equal(nrow(kl$df), 10L)
  testthat::expect_true(kl$sigma_hat > 1.2)
  testthat::expect_equal(kl$coefs_df$ep_qmle, kl$coefs_df$ep_mle * kl$sigma_hat, tolerance = 1e-12)

  m_com <- ajustar_aba3_poisson("mosteiros", usar_offset = TRUE)
  m_sem <- ajustar_aba3_poisson("mosteiros", usar_offset = FALSE)
  testthat::expect_equal(m_sem$taxa_novo / m_com$taxa_novo, 7, tolerance = 1e-10)
  testthat::expect_equal(m_com$taxa_antigo, m_sem$taxa_antigo, tolerance = 1e-10)

  s_nb <- ajustar_aba3_poisson("simulacao", regime = "nb", n = 250L, phi = 1.2)
  testthat::expect_true(s_nb$nb_fit$convergiu)
  testthat::expect_true(abs(s_nb$zeros_esp_nb - s_nb$zeros_obs) < abs(s_nb$zeros_esp_pois - s_nb$zeros_obs))

  s_zip <- ajustar_aba3_poisson("simulacao", regime = "zip", n = 250L, pi_zero = 0.35)
  testthat::expect_true(s_zip$zip_fit$convergiu)
  testthat::expect_true(s_zip$zeros_esp_zip > s_zip$zeros_esp_pois)
})

testthat::test_that("Aba 4: Ligações, prior predictive, IRLS e separação/Hauck-Donner", {
  lk <- curvas_ligacoes_bin(0, 1.5)
  testthat::expect_equal(stats::plogis(0), 0.5)
  testthat::expect_equal(1 - exp(-exp(0)), 1 - exp(-1), tolerance = 1e-12)
  testthat::expect_equal(nrow(lk), 200L)

  pr_l <- simular_prior_predictive("logit", sigma_a = 10, n_sim = 1000L)
  pr_c <- simular_prior_predictive("logit", sigma_a = 1.5, n_sim = 1000L)
  testthat::expect_true(mean(pr_l$p0 < 0.01 | pr_l$p0 > 0.99) > mean(pr_c$p0 < 0.01 | pr_c$p0 > 0.99))

  dc <- dados_cartao_af()
  ir <- executar_irls_logit(dc$x, dc$s, n_trials = dc$n, b_init = c(0, 0), max_iter = 8L)
  m_ref <- stats::glm(cbind(s, n - s) ~ x, family = stats::binomial, data = dc)
  testthat::expect_equal(unname(c(ir$traj$alpha[9L], ir$traj$beta[9L])),
                       unname(stats::coef(m_ref)), tolerance = 1e-6)

  sp0 <- comparar_separacao_glm(simular_separacao_gelman(n = 400L, n_sucessos_black = 0L), prior_scale = 2.5)
  testthat::expect_equal(sp0$n_black_rep, 0L)
  testthat::expect_true(sp0$p_wald_black > 0.5)   # efeito Hauck-Donner
  testthat::expect_true(sp0$p_lrt_black < 1e-4)   # LRT continua rejeitando
  testthat::expect_true(is.finite(sp0$b_black_bayes) && abs(sp0$b_black_bayes) < 8)
  testthat::expect_true(sp0$se_black_bayes < 5)
})

testthat::test_that("Módulos Shiny carregam e renderizam sem erro via testServer", {
  modo_rv <- shiny::reactiveVal("light")

  shiny::testServer(mod_binaria_logit_server, args = list(modo = modo_rv), {
    session$setInputs(fonte = "cartao", escala = "prob", x0 = 25, dx = 1, mostrar_tangente = TRUE,
                      n_sim = 250L, alpha_sim = -0.5, beta_sim = 1.8)
    session$flushReact()
    Sys.sleep(0.25)
    session$flushReact()
    testthat::expect_true(nzchar(output$vb_or))
    testthat::expect_true(nzchar(output$vb_x50))
    testthat::expect_false(is.null(output$tabela_bin))
    session$setInputs(fonte = "challenger", x0 = 65, dx = 1)
    Sys.sleep(0.25)
    session$flushReact()
    testthat::expect_true(grepl("0.9996|0,9996", output$nota_bin))
  })

  shiny::testServer(mod_inferencia_logit_server, args = list(modo = modo_rv), {
    session$setInputs(submodo = "inferencia", fonte_inf = "pena_morte", controlar_dept = TRUE,
                      n_inf = 240L, b1_inf = 1.4, b2_inf = 1.6, nivel_inf = "0.95",
                      fonte_roc = "sim_desbal", corte = 0.50)
    Sys.sleep(0.25)
    session$flushReact()
    testthat::expect_true(nzchar(output$vb1_val))
    testthat::expect_false(is.null(output$tabela_inf))
    session$setInputs(submodo = "roc", corte = 0.25)
    Sys.sleep(0.2)
    session$flushReact()
    testthat::expect_true(nzchar(output$vb1_val))
  })

  shiny::testServer(mod_poisson_contagens_server, args = list(modo = modo_rv), {
    session$setInputs(fonte = "simulacao", regime = "nb", usar_offset = TRUE,
                      n_p = 250L, beta1_p = 0.7, phi = 1.2, pi_zero = 0.35)
    Sys.sleep(0.25)
    session$flushReact()
    testthat::expect_true(nzchar(output$vb_sigma))
    testthat::expect_false(is.null(output$tabela_p))
    session$setInputs(fonte = "mosteiros", usar_offset = FALSE)
    Sys.sleep(0.25)
    session$flushReact()
    testthat::expect_true(nzchar(output$vb4_p_val))
  })

  shiny::testServer(mod_alem_glm_server, args = list(modo = modo_rv), {
    session$setInputs(topico = "separacao", fam_prior = "logit", sigma_a = 1.5,
                      iter_t = 4L, a0_irls = 0, b0_irls = 0, n_suc_black = 0L, escala_cauchy = 2.5)
    Sys.sleep(0.25)
    session$flushReact()
    testthat::expect_true(nzchar(output$vb1_v))
    testthat::expect_false(is.null(output$tabela_alem))
    session$setInputs(topico = "ligacoes_prior", fam_prior = "links")
    Sys.sleep(0.25)
    session$flushReact()
    testthat::expect_true(nzchar(output$vb3_v))
    session$setInputs(topico = "irls", iter_t = 6L)
    Sys.sleep(0.25)
    session$flushReact()
    testthat::expect_true(nzchar(output$vb2_v))
  })
})

testthat::test_that("UI inglesa não vaza português (detector validado em pt)", {
  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(pasta_app)

  # Carrega app em ambiente local
  env_app <- new.env(parent = globalenv())
  sys.source("app.R", envir = env_app)
  html_ui <- as.character(env_app$ui)

  marcadores_pt <- c(
    "Regressão logística", "Binária:", "Conjunto de dados", "Ponto de avaliação",
    "Tamanho da amostra", "Nova amostra", "Entenda", "Cuidados", "Experimente",
    "Sobredispersão", "Separação completa", "Para ir além", "Referências",
    "Escala do gráfico", "Razão de chances", "Curva ROC", "Matriz de confusão"
  )
  achados <- purrr::keep(marcadores_pt, \(m) grepl(m, html_ui, fixed = TRUE))
  if (identical(idioma_teste, "en")) {
    testthat::expect_equal(achados, character(0))
  } else {
    testthat::expect_true(length(achados) >= 10L)
  }
})

testthat::test_that("Auditoria estática de estilo e pacotes", {
  arqs <- c(file.path(pasta_app, "app.R"), modulos)
  txt <- paste(unlist(purrr::map(arqs, readLines, warn = FALSE, encoding = "UTF-8")), collapse = "\n")
  testthat::expect_false(grepl("\\bbase::", txt))
  testthat::expect_false(grepl("\\b(for|while)\\s*\\(", txt))
  testthat::expect_false(grepl("\\b(lapply|sapply)\\s*\\(", txt))
  testthat::expect_false(grepl("\\b(dplyr|tibble|tidyr|MASS|nnet|AER|pROC|ROCR)::", txt))
  testthat::expect_true(grepl("Autor:\\s+Thiago Meireles", txt))
})
